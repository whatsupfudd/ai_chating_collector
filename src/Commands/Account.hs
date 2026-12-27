module Commands.Account
  ( accountCmd
  ) where

import Collector.Core.Model
  ( ChatAccountRow (..)
  , ChatAccountSpec (..)
  , accountAuthStateToText
  )
import Collector.Core.Types (parseVendorId, vendorSlug)
import Collector.Infra.Store.AccountRepo
  ( listAccounts
  , listDueAccounts
  , resetAccountAuth
  , resolveAccountSelector
  , setAccountEnabled
  , setAccountLocator
  , upsertAccount
  )
import Collector.Infra.Store.Types (StoreError, renderStoreError)
import qualified Control.Monad.Cont as Mc
import qualified DB.Connect as Dbc
import Data.Aeson (object)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import Options.Cli (AccountAddCliOpts (..), AccountSubCmd (..))
import qualified Options.Runtime as Rto
import System.Exit (exitFailure)

accountCmd :: AccountSubCmd -> Rto.RunOptions -> IO ()
accountCmd subCmd rtOpts =
  Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \pool ->
    case subCmd of
      AccountAddSC addOpts ->
        case parseVendorId addOpts.vendorAAO of
          Nothing ->
            failAccount
              ( "Unsupported --vendor '"
                  <> addOpts.vendorAAO
                  <> "'. Expected google-aimode, openai-chatgpt, anthropic-claude, google-gemini, or probe."
              )
          Just vend -> do
            let spec =
                  ChatAccountSpec
                    { casVendor = vend
                    , casLabel = addOpts.labelAAO
                    , casProfileLocator = addOpts.locatorAAO
                    , casEntryUrl = addOpts.entryUrlAAO
                    , casWirePattern = addOpts.wirePatternAAO
                    , casDomSelector = fromMaybe "main, #rcnt, body" addOpts.domSelectorAAO
                    , casPollIntervalSec = fromIntegral addOpts.intervalSecAAO
                    , casTopKRecent = fromIntegral addOpts.topKRecentAAO
                    , casEnabled = not addOpts.disabledAAO
                    , casAccountMeta = object []
                    }
            eiRow <- upsertAccount pool spec
            case eiRow of
              Left err -> failStore err
              Right row -> do
                putStrLn "@[account add] registered account:"
                putStrLn ("  " <> T.unpack (formatAccountRow row))

      AccountListSC onlyDue -> do
        now <- getCurrentTime
        eiRows <-
          if onlyDue
            then listDueAccounts pool now
            else listAccounts pool
        case eiRows of
          Left err -> failStore err
          Right [] ->
            putStrLn $
              "@[account list] 0 accounts"
                <> (if onlyDue then " currently due." else " registered.")
          Right rows -> do
            putStrLn $
              "@[account list] "
                <> show (length rows)
                <> " account(s)"
                <> (if onlyDue then " due:" else ":")
            mapM_ (putStrLn . ("  " <>) . T.unpack . formatAccountRow) rows

      AccountEnableSC sel ->
        withResolved pool sel $ \row -> do
          eiUpdated <- setAccountEnabled pool row.carUid True
          case eiUpdated of
            Left err -> failStore err
            Right updated ->
              putStrLn $ "@[account enable] " <> T.unpack (formatAccountRow updated)

      AccountDisableSC sel ->
        withResolved pool sel $ \row -> do
          eiUpdated <- setAccountEnabled pool row.carUid False
          case eiUpdated of
            Left err -> failStore err
            Right updated ->
              putStrLn $ "@[account disable] " <> T.unpack (formatAccountRow updated)

      AccountSetLocatorSC sel newLoc ->
        withResolved pool sel $ \row -> do
          eiUpdated <- setAccountLocator pool row.carUid newLoc
          case eiUpdated of
            Left err -> failStore err
            Right updated ->
              putStrLn $ "@[account set-locator] " <> T.unpack (formatAccountRow updated)

      AccountResetAuthSC sel ->
        withResolved pool sel $ \row -> do
          eiUpdated <- resetAccountAuth pool row.carUid
          case eiUpdated of
            Left err -> failStore err
            Right updated ->
              putStrLn $ "@[account reset-auth] " <> T.unpack (formatAccountRow updated)
  where
    withResolved pool sel action = do
      eiRow <- resolveAccountSelector pool sel
      case eiRow of
        Left err -> failStore err
        Right row -> action row

formatAccountRow :: ChatAccountRow -> Text
formatAccountRow r =
  "uid="
    <> T.pack (show r.carUid)
    <> " eid="
    <> UUID.toText r.carEid
    <> " vendor="
    <> vendorSlug r.carVendor
    <> " label="
    <> T.pack (show r.carLabel)
    <> " locator="
    <> T.pack (show r.carProfileLocator)
    <> " enabled="
    <> T.pack (show r.carEnabled)
    <> " auth="
    <> accountAuthStateToText r.carAuthStatus
    <> " interval="
    <> T.pack (show r.carPollIntervalSec)
    <> "s url="
    <> r.carEntryUrl

failStore :: StoreError -> IO a
failStore = failAccount . renderStoreError

failAccount :: Text -> IO a
failAccount msg = do
  putStrLn $ "@[account] ERROR: " <> T.unpack msg
  exitFailure
