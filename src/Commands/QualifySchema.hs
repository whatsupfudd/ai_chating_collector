module Commands.QualifySchema
  ( qualifySchemaCmd
  ) where

import Collector.Infra.Store.SchemaSpec
  ( CatalogSnapshot (..)
  , InstalledRevision (..)
  , expectedRevisionCode
  , expectedSchemaVersion
  , verifyCatalogSnapshot
  , verifyDdlScript
  )
import qualified Control.Exception as Cexc
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import qualified DB.Opers as Dbo
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hasql.Pool (use)
import Options.Cli (QualifySchemaCliOpts (..))
import qualified Options.Runtime as Rto
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

qualifySchemaCmd :: QualifySchemaCliOpts -> Rto.RunOptions -> IO ()
qualifySchemaCmd cliOpts rtOpts = do
  let sqlPath = cliOpts.sqlFileQSO
  putStrLn $ "@[qualify-schema] step 1/2: offline DDL contract verification (" <> sqlPath <> ")..."
  fileExists <- doesFileExist sqlPath
  if not fileExists
    then failSchema ("SQL DDL file not found: " <> sqlPath)
    else pure ()

  rawBytes <- BS.readFile sqlPath
  sqlText <-
    case TE.decodeUtf8' rawBytes of
      Left err -> failSchema ("Invalid UTF-8 in SQL DDL file: " <> show err)
      Right txt -> pure txt

  case verifyDdlScript sqlText of
    issues@(_ : _) ->
      failSchema
        ( "Offline DDL contract mismatch ("
            <> show (length issues)
            <> " issue(s)):\n  - "
            <> T.unpack (T.intercalate "\n  - " issues)
        )
    [] ->
      putStrLn "@[qualify-schema] offline DDL contract verified cleanly."

  if cliOpts.offlineOnlyQSO
    then
      putStrLn $
        "@[qualify-schema] QUALIFICATION PASSED (offline DDL mode, target revision "
          <> T.unpack expectedRevisionCode
          <> " v"
          <> show expectedSchemaVersion
          <> ")."
    else do
      putStrLn "@[qualify-schema] step 2/2: live PostgreSQL catalog verification..."
      eiDbOutcome <-
        Cexc.try $
          Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool -> do
            applyRes <-
              if cliOpts.applyDdlQSO
                then do
                  putStrLn $ "@[qualify-schema] applying migration script " <> sqlPath <> "..."
                  use pool (Dbo.applyRawDdl rawBytes)
                else pure (Right ())
            case applyRes of
              Left err -> pure (Left ("DDL execution failed: " <> show err))
              Right () -> do
                snapRes <- use pool Dbo.inspectChatCatalog
                pure $ case snapRes of
                  Left err -> Left ("Catalog inspection failed: " <> show err)
                  Right snap -> Right snap

      case (eiDbOutcome :: Either Cexc.SomeException (Either String CatalogSnapshot)) of
        Left ex ->
          failSchema ("Database connection exception: " <> show ex)
        Right (Left dbErr) ->
          failSchema dbErr
        Right (Right snap) ->
          case verifyCatalogSnapshot snap of
            issues@(_ : _) ->
              failSchema
                ( "Live PostgreSQL catalog failed COL-WD02-B checks ("
                    <> show (length issues)
                    <> " issue(s)):\n  - "
                    <> T.unpack (T.intercalate "\n  - " issues)
                    <> if cliOpts.applyDdlQSO
                      then ""
                      else "\n  Hint: re-run with '--apply' (or apply Support/001_chat_core.sql via psql) to install the schema."
                )
            [] -> do
              let revCodes = [r.irCode <> "@v" <> T.pack (show r.irVersion) | r <- snap.snapRevisions]
              putStrLn $
                "@[qualify-schema] QUALIFICATION PASSED (COL-WD02-B): tables="
                  <> show (Set.size snap.snapTables)
                  <> ", views="
                  <> show (Set.size snap.snapViews)
                  <> ", columns="
                  <> show (Map.size snap.snapColumns)
                  <> ", constraints="
                  <> show (Map.size snap.snapConstraints)
                  <> ", indexes="
                  <> show (Map.size snap.snapIndexes)
                  <> ", revisions="
                  <> T.unpack (T.intercalate "," revCodes)
                  <> "."

failSchema :: String -> IO a
failSchema msg = do
  putStrLn $ "@[qualify-schema] QUALIFICATION FAILED: " <> msg
  exitFailure
