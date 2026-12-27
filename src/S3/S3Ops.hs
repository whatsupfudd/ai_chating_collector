{-# LANGUAGE ScopedTypeVariables #-}

module S3.S3Ops
  ( makeS3Conn
  , withBucket
  , ensureBucket
  , streamHttpResponseToS3
  , putStream
  , putFromText
  , putBytesWithContentType
  , putFile
  , getFile
  , getFileB
  , getStream
  , getBytes
  , listFiles
  , listFilesWith
  , deleteFile
  ) where

import Conduit (foldlC, liftIO, runConduit, sinkFile, sinkList, (.|))
import qualified Control.Exception as Cexc
import qualified Control.Monad.Reader as Cmr
import qualified Data.ByteString as Bs
import qualified Data.ByteString.Lazy as Lbs
import Data.Conduit (ConduitT, yield)
import Data.Conduit.Binary (sinkLbs)
import Data.Int (Int64)
import Data.String (fromString)
import Data.Text (Text, unpack)
import qualified Data.Text as T
import qualified Data.Vector as Vc
import qualified Network.HTTP.Client as Hc
import qualified Network.HTTP.Client.Conduit as Hcc
import qualified Network.HTTP.Types.Status as Hs
import qualified Network.Minio as Mn
import S3.Types (S3Config (..), S3Conn (..))
import UnliftIO (throwIO, try)

makeS3Conn :: S3Config -> S3Conn
makeS3Conn conf =
  let creds =
        Mn.CredentialValue
          (Mn.AccessKey conf.user)
          (fromString (unpack conf.passwd))
          Nothing
      ciHost :: Mn.ConnectInfo
      ciHost = fromString (unpack conf.host)
      connInfo =
        if T.null (T.strip conf.region)
          then Mn.setCreds creds ciHost
          else Mn.setRegion conf.region (Mn.setCreds creds ciHost)
   in S3Conn
        { bucketCn = conf.bucket
        , credentialsCn = creds
        , connInfoCn = connInfo
        }

withBucket :: S3Conn -> Text -> S3Conn
withBucket conn targetBucket =
  conn {bucketCn = targetBucket}

ensureBucket :: S3Conn -> IO (Either String ())
ensureBucket s3Conf = do
  res <-
    Mn.runMinio s3Conf.connInfoCn $ do
      exists <- Mn.bucketExists s3Conf.bucketCn
      if exists
        then pure ()
        else do
          bErr <- try (Mn.makeBucket s3Conf.bucketCn Nothing)
          case bErr of
            Left Mn.BucketAlreadyOwnedByYou -> pure ()
            Left e -> throwIO e
            Right () -> pure ()
  pure $ case res of
    Left err -> Left ("@[ensureBucket] bucket check/create failed due to " <> show err)
    Right () -> Right ()

streamHttpResponseToS3 :: S3Conn -> Hc.Manager -> Hcc.Request -> Text -> IO (Either String Int64)
streamHttpResponseToS3 s3Conn manager request objectKey = do
  rezA <-
    Cexc.try $
      Cmr.runReaderT
        ( Hcc.withResponse request $ \response ->
            if Hc.responseStatus response /= Hs.status200
              then pure . Left $ "HTTP error: " <> show (Hc.responseStatus response)
              else do
                let bodyReader = Hcc.responseBody response
                liftIO $ putStream s3Conn objectKey bodyReader Nothing
        )
        manager ::
      IO (Either Cexc.SomeException (Either String ()))
  case rezA of
    Left err -> pure . Left $ "@[streamHttpResponseToS3] http exception: " <> show err
    Right (Left err) ->
      pure . Left $ "@[streamHttpResponseToS3] withResponse/putStream err: " <> err
    Right (Right ()) -> do
      eiSize <-
        Mn.runMinio s3Conn.connInfoCn $ do
          objRes <- Mn.getObject s3Conn.bucketCn objectKey Mn.defaultGetObjectOptions
          pure (Mn.oiSize (Mn.gorObjectInfo objRes))
      pure $ case eiSize of
        Left err -> Left ("@[streamHttpResponseToS3] getObject err: " <> show err)
        Right sz -> Right sz

putStream :: S3Conn -> Text -> ConduitT () Bs.ByteString Mn.Minio () -> Maybe Int64 -> IO (Either String ())
putStream s3Conf locator srcStream mbSize = do
  res <-
    Mn.runMinio s3Conf.connInfoCn $
      Mn.putObject s3Conf.bucketCn locator srcStream mbSize Mn.defaultPutObjectOptions
  pure $ case res of
    Left e -> Left ("@[putStream] object upload failed due to " <> show e)
    Right () -> Right ()

putFromText :: S3Conn -> Text -> Bs.ByteString -> Maybe Int64 -> IO (Either String ())
putFromText s3Conf locator rawData mbSize = do
  let effectiveSize =
        case mbSize of
          Just sz -> Just sz
          Nothing -> Just (fromIntegral (Bs.length rawData))
  res <-
    Mn.runMinio s3Conf.connInfoCn $
      Mn.putObject s3Conf.bucketCn locator (yield rawData) effectiveSize Mn.defaultPutObjectOptions
  pure $ case res of
    Left e -> Left ("@[putFromText] object upload failed due to " <> show e)
    Right () -> Right ()

putBytesWithContentType :: S3Conn -> Text -> Text -> Bs.ByteString -> IO (Either String ())
putBytesWithContentType s3Conf locator contentType rawBytes = do
  let byteLen = fromIntegral (Bs.length rawBytes) :: Int64
      cleanCt = T.strip contentType
      putOpts =
        if T.null cleanCt
          then Mn.defaultPutObjectOptions
          else Mn.defaultPutObjectOptions {Mn.pooContentType = Just cleanCt}
  res <-
    Mn.runMinio s3Conf.connInfoCn $
      Mn.putObject s3Conf.bucketCn locator (yield rawBytes) (Just byteLen) putOpts
  pure $ case res of
    Left e -> Left ("@[putBytesWithContentType] object upload failed due to " <> show e)
    Right () -> Right ()

putFile :: S3Conn -> FilePath -> Text -> IO (Either String ())
putFile s3Conf filePath locator = do
  res <-
    Mn.runMinio s3Conf.connInfoCn $ do
      exists <- Mn.bucketExists s3Conf.bucketCn
      if exists
        then pure ()
        else do
          bErr <- try (Mn.makeBucket s3Conf.bucketCn Nothing)
          case bErr of
            Left Mn.BucketAlreadyOwnedByYou -> pure ()
            Left e -> throwIO e
            Right () -> pure ()
      Mn.fPutObject s3Conf.bucketCn locator filePath Mn.defaultPutObjectOptions
  pure $ case res of
    Left e -> Left ("@[putFile] file upload failed due to " <> show e)
    Right () -> Right ()

getFile :: S3Conn -> Text -> FilePath -> IO (Either String ())
getFile s3Conf locator filePath = do
  res <-
    Mn.runMinio s3Conf.connInfoCn $
      Mn.fGetObject s3Conf.bucketCn locator filePath Mn.defaultGetObjectOptions
  pure $ case res of
    Left e -> Left ("@[getFile] file download failed due to " <> show e)
    Right () -> Right ()

getFileB :: S3Conn -> Text -> FilePath -> IO (Either String ())
getFileB s3Conf locator filePath = do
  res <-
    Mn.runMinio s3Conf.connInfoCn $ do
      rezA <- Mn.getObject s3Conf.bucketCn locator Mn.defaultGetObjectOptions
      runConduit (Mn.gorObjectStream rezA .| sinkFile filePath)
  pure $ case res of
    Left e -> Left ("@[getFileB] file download failed due to " <> show e)
    Right () -> Right ()

getStream :: S3Conn -> Text -> IO (Either String Lbs.ByteString)
getStream s3Conf locator = do
  rezA <-
    Mn.runMinio s3Conf.connInfoCn $ do
      objData <- Mn.getObject s3Conf.bucketCn locator Mn.defaultGetObjectOptions
      runConduit (Mn.gorObjectStream objData .| sinkLbs)
  pure $ case rezA of
    Left err -> Left ("@[getStream] object download failed due to " <> show err)
    Right lbs -> Right lbs

getBytes :: S3Conn -> Text -> IO (Either String Bs.ByteString)
getBytes s3Conf locator =
  fmap Lbs.toStrict <$> getStream s3Conf locator

listFiles :: S3Conn -> Maybe Text -> IO (Either String [FilePath])
listFiles s3Conf mbPrefix = do
  rezA <-
    Mn.runMinio s3Conf.connInfoCn $
      runConduit (Mn.listObjects s3Conf.bucketCn mbPrefix False .| sinkList)
  pure $ case rezA of
    Left err -> Left ("@[listFiles] " <> show err)
    Right listItems -> Right (map (unpack . itemToText) listItems)

itemToText :: Mn.ListItem -> Text
itemToText anItem =
  case anItem of
    Mn.ListItemPrefix p -> p
    Mn.ListItemObject o -> Mn.oiObject o

listFilesWith :: S3Conn -> Vc.Vector Text -> IO (Either String [FilePath])
listFilesWith s3Conf prefixes = do
  mgr <- Hc.newManager Hc.defaultManagerSettings
  conn <- Mn.mkMinioConn s3Conf.connInfoCn mgr
  rezA <-
    mapM
      ( \aPath ->
          Mn.runMinioWith conn $
            runConduit
              ( Mn.listObjects s3Conf.bucketCn (Just aPath) True
                  .| foldlC (\accum item -> accum <> [unpack (itemToText item)]) []
              )
      )
      prefixes
  let (allFound, errors) =
        foldl
          ( \(items, errs) rez ->
              case rez of
                Left anErr ->
                  let errMsg = "e: " <> show anErr
                   in (items, if null errs then errMsg else errs <> ", " <> errMsg)
                Right aList -> (items <> aList, errs)
          )
          ([], "")
          rezA
  pure $ case errors of
    "" -> Right allFound
    errSummary -> Left errSummary

deleteFile :: S3Conn -> Text -> IO (Either String ())
deleteFile s3Conf locator = do
  res <-
    Mn.runMinio s3Conf.connInfoCn $
      Mn.removeObject s3Conf.bucketCn locator
  pure $ case res of
    Left e -> Left ("@[deleteFile] object deletion failed due to " <> show e)
    Right () -> Right ()