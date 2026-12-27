#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd02d directory. No Git, DB or network operations.
module Main where

import Control.Monad (filterM, forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , makeAbsolute
  )
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))

baseEdits :: [(FilePath, [(T.Text, T.Text)])]
baseEdits =
  [ ( "package.yaml"
    , [ ( "version:             0.1.2.3"
        , "version:             0.1.2.4"
        )
      , ( "- ci/integrate_02c.hs\n- Support/001_chat_core.sql"
        , "- ci/integrate_02c.hs\n- ci/integrate_02d.hs\n- Support/001_chat_core.sql"
        )
      , ( "  - tagsoup\n  - uuid\n  - websockets"
        , "  - tagsoup\n  - uuid\n  - websockets\n  # For COL-WD02-D S3 raw storage (minio-hs):\n  - conduit\n  - conduit-extra\n  - http-conduit\n  - minio-hs\n  - unliftio"
        )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.2.3 - 2026-12-26"
        , "## Unreleased\n\n## 0.1.2.4 - 2026-12-27\n- COL-WD02-D: FUDD minio-hs S3 raw storage (S3.S3Ops), content-addressed S3 + PostgreSQL RawVault with pre-upload SHA-256 deduplication and readback integrity verification, dual-store daemon sync wiring, and live end-to-end storage qualification (qualify-storage).\n\n## 0.1.2.3 - 2026-12-26"
        )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD02-C — PostgreSQL repositories, sequence delta engine & account-driven scheduling (0.1.2.3).**"
        , "**Development increment: COL-WD02-D — S3 raw vault (minio-hs) & dual-store PostgreSQL/S3 integration (0.1.2.4).**"
        )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md), [docs/COL-WD02A.md](docs/COL-WD02A.md), [docs/COL-WD02B.md](docs/COL-WD02B.md), and [docs/COL-WD02C.md](docs/COL-WD02C.md) for architecture and validation details."
        , "6. Qualify content-addressed S3 (`minio-hs`) + PostgreSQL dual-store persistence:\n   ```bash\n   stack exec -- collector -c examples/config.yaml qualify-storage --apply-schema\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md), [docs/COL-WD02A.md](docs/COL-WD02A.md), [docs/COL-WD02B.md](docs/COL-WD02B.md), [docs/COL-WD02C.md](docs/COL-WD02C.md), and [docs/COL-WD02D.md](docs/COL-WD02D.md) for architecture and validation details."
        )
      ]
    )
  , ( "src/S3/Types.hs"
    , [ ( "module S3.Types\n  ( S3Config (..)\n  , defaultS3Conf\n  ) where\n\nimport Data.Aeson (FromJSON, ToJSON)\nimport Data.Text (Text)\nimport GHC.Generics (Generic)"
        , "module S3.Types\n  ( S3Config (..)\n  , S3Conn (..)\n  , defaultS3Conf\n  ) where\n\nimport Data.Aeson (FromJSON, ToJSON)\nimport Data.Text (Text)\nimport GHC.Generics (Generic)\nimport qualified Network.Minio as Mn"
        )
      , ( "defaultS3Conf :: S3Config"
        , "data S3Conn = S3Conn\n  { bucketCn :: Text\n  , credentialsCn :: Mn.CredentialValue\n  , connInfoCn :: Mn.ConnectInfo\n  }\n\ndefaultS3Conf :: S3Config"
        )
      ]
    )
  , ( "src/Collector/Orchestration/AccountSync.hs"
    , [ ( "  , MessageRole (..)\n  , SyncRunOutcome (..)\n  )"
        , "  , MessageRole (..)\n  , RawCaptureKind (..)\n  , RawObjectRow (..)\n  , SyncRunOutcome (..)\n  )"
        )
      , ( "import Collector.Infra.Store.ConvRepo (upsertConversation)\nimport Collector.Infra.Store.DeltaPlan (accountToTarget)\nimport Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)"
        , "import Collector.Infra.Store.ConvRepo (upsertConversation)\nimport Collector.Infra.Store.DeltaPlan (accountToTarget)\nimport Collector.Infra.Store.RawVault\n  ( VaultReceipt (..)\n  , archiveRawCapture\n  , serializeBundleNdjson\n  )\nimport Collector.Infra.Store.SchemaSpec (verifyCatalogSnapshot)\nimport S3.Types (S3Conn (..))"
        )
      , ( "data AccountSyncSummary\n  = AccountSyncOk ChatAccountRow UpsertReport\n  | AccountSyncFailed ChatAccountRow Text\n  deriving stock (Eq, Show)"
        , "data AccountSyncSummary\n  = AccountSyncOk ChatAccountRow UpsertReport (Maybe VaultReceipt)\n  | AccountSyncFailed ChatAccountRow Text\n  deriving stock (Eq, Show)"
        )
      , ( "syncRegisteredAccount ::\n  Pool ->\n  BrowserConfig ->\n  (VendorId -> VendorDriver) ->\n  ChatAccountRow ->\n  IO AccountSyncSummary\nsyncRegisteredAccount pool baseBrowserCfg resolveDriver acct = do"
        , "syncRegisteredAccount ::\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  (VendorId -> VendorDriver) ->\n  ChatAccountRow ->\n  IO AccountSyncSummary\nsyncRegisteredAccount pool baseBrowserCfg mbS3Conn resolveDriver acct = do"
        )
      , ( "        Right bundle -> do\n          let probeConv = probeBundleToConversation acct bundle\n          eiUpsert <- upsertConversation pool acct.carUid Nothing probeConv\n          case eiUpsert of\n            Left stErr -> do\n              let errTxt = renderStoreError stErr\n              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeStorageError zeroSyncRunCounts (Just errTxt)\n              pure (AccountSyncFailed acct errTxt)\n            Right report -> do\n              let counts =\n                    case report.urOutcome of\n                      ConvInserted ->\n                        SyncRunCounts {srcDiscovered = 1, srcSkipped = 0, srcInserted = 1, srcUpdated = 0}\n                      ConvUnchanged ->\n                        SyncRunCounts {srcDiscovered = 1, srcSkipped = 1, srcInserted = 0, srcUpdated = 0}\n                      ConvUpdated ->\n                        SyncRunCounts {srcDiscovered = 1, srcSkipped = 0, srcInserted = 0, srcUpdated = 1}\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk counts Nothing\n              pure (AccountSyncOk acct report)"
        , "        Right bundle -> do\n          let probeConv = probeBundleToConversation acct bundle\n          eiVault <-\n            case mbS3Conn of\n              Nothing -> pure (Right Nothing)\n              Just s3Conn -> do\n                let rawBytes = serializeBundleNdjson bundle\n                fmap Just\n                  <$> archiveRawCapture\n                    pool\n                    s3Conn\n                    acct\n                    (Just probeConv.ccVendorThreadId)\n                    CaptureProbeBundle\n                    (Just \"application/x-ndjson\")\n                    finishedAt\n                    rawBytes\n          case eiVault of\n            Left s3Err -> do\n              let errTxt = \"S3 raw vault error: \" <> s3Err\n              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeStorageError zeroSyncRunCounts (Just errTxt)\n              pure (AccountSyncFailed acct errTxt)\n            Right mbReceipt -> do\n              let mbRawFk = fmap (\\vr -> vr.vrRawRow.rorUid) mbReceipt\n              eiUpsert <- upsertConversation pool acct.carUid mbRawFk probeConv\n              case eiUpsert of\n                Left stErr -> do\n                  let errTxt = renderStoreError stErr\n                  _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt\n                  _ <- finishSyncRun pool runUid finishedAt OutcomeStorageError zeroSyncRunCounts (Just errTxt)\n                  pure (AccountSyncFailed acct errTxt)\n                Right report -> do\n                  let counts =\n                        case report.urOutcome of\n                          ConvInserted ->\n                            SyncRunCounts {srcDiscovered = 1, srcSkipped = 0, srcInserted = 1, srcUpdated = 0}\n                          ConvUnchanged ->\n                            SyncRunCounts {srcDiscovered = 1, srcSkipped = 1, srcInserted = 0, srcUpdated = 0}\n                          ConvUpdated ->\n                            SyncRunCounts {srcDiscovered = 1, srcSkipped = 0, srcInserted = 0, srcUpdated = 1}\n                  _ <- recordAccountPollOk pool acct.carUid finishedAt\n                  _ <- finishSyncRun pool runUid finishedAt OutcomeOk counts Nothing\n                  pure (AccountSyncOk acct report mbReceipt)"
        )
      , ( "syncAccountsBatch ::\n  DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  Int ->\n  (VendorId -> VendorDriver) ->\n  Maybe Text ->\n  Bool ->\n  IO (Either Text [AccountSyncSummary])\nsyncAccountsBatch handle pool browserCfg pacingMs resolveDriver mbSelector onlyDue = do"
        , "syncAccountsBatch ::\n  DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  Int ->\n  (VendorId -> VendorDriver) ->\n  Maybe Text ->\n  Bool ->\n  IO (Either Text [AccountSyncSummary])\nsyncAccountsBatch handle pool browserCfg mbS3Conn pacingMs resolveDriver mbSelector onlyDue = do"
        )
      , ( "          summary <- syncRegisteredAccount pool browserCfg resolveDriver acct"
        , "          summary <- syncRegisteredAccount pool browserCfg mbS3Conn resolveDriver acct"
        )
      , ( "runDbDaemonLoop ::\n  DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  DaemonConfig ->\n  (VendorId -> VendorDriver) ->\n  Maybe Text ->\n  IO ()\nrunDbDaemonLoop handle pool browserCfg daemonCfg resolveDriver mbSelector = do\n  hSetBuffering stdout LineBuffering\n  putStrLn $\n    \"@[Daemon/DB] starting PostgreSQL account-driven loop (interval=\""
        , "runDbDaemonLoop ::\n  DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  DaemonConfig ->\n  (VendorId -> VendorDriver) ->\n  Maybe Text ->\n  IO ()\nrunDbDaemonLoop handle pool browserCfg mbS3Conn daemonCfg resolveDriver mbSelector = do\n  hSetBuffering stdout LineBuffering\n  putStrLn $\n    \"@[Daemon/DB] starting PostgreSQL account-driven loop (s3=\"\n      <> maybe \"disabled\" (\\c -> T.unpack c.bucketCn) mbS3Conn\n      <> \", interval=\""
        )
      , ( "          eiSummaries <-\n            syncAccountsBatch\n              handle\n              pool\n              browserCfg\n              daemonCfg.threadPacingMsDC\n              resolveDriver\n              mbSelector\n              onlyDue"
        , "          eiSummaries <-\n            syncAccountsBatch\n              handle\n              pool\n              browserCfg\n              mbS3Conn\n              daemonCfg.threadPacingMsDC\n              resolveDriver\n              mbSelector\n              onlyDue"
        )
      , ( "  case summary of\n    AccountSyncOk acct rep ->\n      \"[OK] account=\"\n        <> acct.carLabel\n        <> \" (\"\n        <> vendorSlug acct.carVendor\n        <> \", uid=\"\n        <> T.pack (show acct.carUid)\n        <> \") outcome=\"\n        <> T.pack (show rep.urOutcome)\n        <> \" convUid=\"\n        <> T.pack (show rep.urConversationUid)\n        <> \" msgs=\"\n        <> T.pack (show rep.urTotalMessages)\n        <> \" (kept=\"\n        <> T.pack (show rep.urKeptPrefixCount)\n        <> \", ins=\"\n        <> T.pack (show rep.urInsertedMessages)\n        <> \", arch=\"\n        <> T.pack (show rep.urArchivedMessages)\n        <> \")\""
        , "  case summary of\n    AccountSyncOk acct rep mbVr ->\n      \"[OK] account=\"\n        <> acct.carLabel\n        <> \" (\"\n        <> vendorSlug acct.carVendor\n        <> \", uid=\"\n        <> T.pack (show acct.carUid)\n        <> \") outcome=\"\n        <> T.pack (show rep.urOutcome)\n        <> \" convUid=\"\n        <> T.pack (show rep.urConversationUid)\n        <> \" msgs=\"\n        <> T.pack (show rep.urTotalMessages)\n        <> \" (kept=\"\n        <> T.pack (show rep.urKeptPrefixCount)\n        <> \", ins=\"\n        <> T.pack (show rep.urInsertedMessages)\n        <> \", arch=\"\n        <> T.pack (show rep.urArchivedMessages)\n        <> \")\"\n        <> maybe \"\" (\\vr -> \" rawS3=\" <> T.pack (show vr.vrOutcome)) mbVr"
        )
      ]
    )
  , ( "src/Commands/Daemon.hs"
    , [ ( "import qualified DB.Connect as Dbc\nimport Options.Cli (DaemonCliOpts (..))\nimport qualified Options.Runtime as Rto"
        , "import qualified DB.Connect as Dbc\nimport Options.Cli (DaemonCliOpts (..))\nimport qualified Options.Runtime as Rto\nimport qualified S3.S3Ops as S3Ops"
        )
      , ( "  if cliOpts.fromDbDCO\n    then\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        withManagedBrowser browserCfg $\n          runDbDaemonLoop handle pool browserCfg daemonCfg driverForVendor cliOpts.accountFilterDCO"
        , "  let mbS3Conn = fmap S3Ops.makeS3Conn rtOpts.s3store\n  if cliOpts.fromDbDCO\n    then\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        withManagedBrowser browserCfg $\n          runDbDaemonLoop handle pool browserCfg mbS3Conn daemonCfg driverForVendor cliOpts.accountFilterDCO"
        )
      ]
    )
  , ( "src/Commands/SyncOnce.hs"
    , [ ( "import Options.Cli (SyncOnceCliOpts (..))\nimport qualified Options.Runtime as Rto\nimport System.Exit (exitFailure)"
        , "import Options.Cli (SyncOnceCliOpts (..))\nimport qualified Options.Runtime as Rto\nimport qualified S3.S3Ops as S3Ops\nimport System.Exit (exitFailure)"
        )
      , ( "  if cliOpts.fromDbSCO\n    then do\n      handle <- newDaemonHandle\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        withManagedBrowser browserCfg $ do\n          eiSummaries <-\n            syncAccountsBatch\n              handle\n              pool\n              browserCfg\n              rtOpts.daemonConf.threadPacingMsDC\n              driverForVendor\n              cliOpts.accountFilterSCO\n              False"
        , "  let mbS3Conn = fmap S3Ops.makeS3Conn rtOpts.s3store\n  if cliOpts.fromDbSCO\n    then do\n      handle <- newDaemonHandle\n      Mc.runContT (Dbc.startPg rtOpts.pgDbConf) $ \\pool ->\n        withManagedBrowser browserCfg $ do\n          eiSummaries <-\n            syncAccountsBatch\n              handle\n              pool\n              browserCfg\n              mbS3Conn\n              rtOpts.daemonConf.threadPacingMsDC\n              driverForVendor\n              cliOpts.accountFilterSCO\n              False"
        )
      , ( "let anyFailed = any (\\s -> case s of AccountSyncFailed _ _ -> True; AccountSyncOk _ _ -> False) summaries"
        , "let anyFailed = any (\\s -> case s of AccountSyncFailed _ _ -> True; AccountSyncOk {} -> False) summaries"
        )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.Account\n  , module Commands.QualifyDb\n )"
        , "  , module Commands.Account\n  , module Commands.QualifyDb\n  , module Commands.QualifyStorage\n )"
        )
      , ( "import Commands.Account\nimport Commands.QualifyDb"
        , "import Commands.Account\nimport Commands.QualifyDb\nimport Commands.QualifyStorage"
        )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.AccountCmd aOpts -> Cmd.accountCmd aOpts\n            Opt.QualifyDbCmd qdOpts -> Cmd.qualifyDbCmd qdOpts"
        , "            Opt.AccountCmd aOpts -> Cmd.accountCmd aOpts\n            Opt.QualifyDbCmd qdOpts -> Cmd.qualifyDbCmd qdOpts\n            Opt.QualifyStorageCmd qstOpts -> Cmd.qualifyStorageCmd qstOpts"
        )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "data QualifyDbCliOpts = QualifyDbCliOpts {\n    sqlFileQDO :: FilePath\n  , applySchemaQDO :: Bool\n  }\n  deriving stock (Show)\n\ndata Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  | QualifySchemaCmd QualifySchemaCliOpts\n  | AccountCmd AccountSubCmd\n  | QualifyDbCmd QualifyDbCliOpts\n  deriving stock (Show)"
        , "data QualifyDbCliOpts = QualifyDbCliOpts {\n    sqlFileQDO :: FilePath\n  , applySchemaQDO :: Bool\n  }\n  deriving stock (Show)\n\ndata QualifyStorageCliOpts = QualifyStorageCliOpts {\n    sqlFileQSTO :: FilePath\n  , applySchemaQSTO :: Bool\n  , skipCdpQSTO :: Bool\n  , cdpHostQSTO :: Maybe Text\n  , cdpPortQSTO :: Maybe Int\n  , autoLaunchQSTO :: Bool\n  , fixtureHostQSTO :: Maybe Text\n  , fixtureBindQSTO :: Maybe Text\n  , fixturePortQSTO :: Maybe Int\n  }\n  deriving stock (Show)\n\ndata Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  | QualifySchemaCmd QualifySchemaCliOpts\n  | AccountCmd AccountSubCmd\n  | QualifyDbCmd QualifyDbCliOpts\n  | QualifyStorageCmd QualifyStorageCliOpts\n  deriving stock (Show)"
        )
      , ( "      , (\"qualify-db\", qualifyDbOptsP, \"Qualify live PostgreSQL repositories and non-alternating sequence delta storage.\")\n      ]"
        , "      , (\"qualify-db\", qualifyDbOptsP, \"Qualify live PostgreSQL repositories and non-alternating sequence delta storage.\")\n      , (\"qualify-storage\", qualifyStorageOptsP, \"Qualify minio-hs S3 raw vault, SHA-256 deduplication, and dual S3/PostgreSQL persistence.\")\n      ]"
        )
      , ( "      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running transactional DB qualification.\")"
        , "      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running transactional DB qualification.\")\n\nqualifyStorageOptsP :: Parser Command\nqualifyStorageOptsP =\n  fmap QualifyStorageCmd $\n    QualifyStorageCliOpts\n      <$> strOption (long \"sql-file\" <> value \"Support/001_chat_core.sql\" <> showDefault <> metavar \"SQLFILE\" <> help \"Path to Support/001_chat_core.sql when --apply-schema is used.\")\n      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running dual-store qualification.\")\n      <*> switch (long \"skip-cdp\" <> help \"Qualify S3 + PostgreSQL vault and deduplication without requiring a live Chromium CDP target.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
        )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\nimport qualified Wd02b\nimport qualified Wd02c\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests"
        , "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\nimport qualified Wd02b\nimport qualified Wd02c\nimport qualified Wd02d\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests"
        )
      ]
    )
  ]

resolveMinioLocalPath :: FilePath -> IO T.Text
resolveMinioLocalPath repoDir = do
  let candidates =
        [ "../LocalPkgs/minio-hs"
        , "../../LocalPkgs/minio-hs"
        , "../../../LocalPkgs/minio-hs"
        ]
  found <- filterM (\rel -> doesDirectoryExist (repoDir </> rel)) candidates
  case found of
    (firstHit : _) -> do
      when (firstHit /= "../LocalPkgs/minio-hs") $
        putStrLn ("Note: auto-detected local minio-hs directory at " ++ firstHit ++ " relative to checkout")
      pure (T.pack firstHit)
    [] -> pure "../LocalPkgs/minio-hs"

applyEdit :: FilePath -> T.Text -> (T.Text, T.Text) -> IO T.Text
applyEdit path body (old, new)
  | T.count old body /= 1 =
      die ("Missing or ambiguous baseline anchor in " ++ path ++ ": " ++ T.unpack old)
  | otherwise = pure (T.replace old new body)

walk :: FilePath -> IO [FilePath]
walk root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      names <- sort <$> listDirectory root
      fmap concat $ forM names $ \n -> do
        let p = root </> n
        directory <- doesDirectoryExist p
        if directory then walk p else pure [p]

main :: IO ()
main = do
  args <- getArgs
  (repo, mode) <- case args of
    [r, m] | m `elem` ["--check", "--apply"] -> (,) <$> makeAbsolute r <*> pure m
    _ -> die "usage: runghc ci/integrate_02d.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/S3/S3Ops.hs"
  unless exists (die "Run from extracted col-wd02d directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "stack.yaml"
    , "Support/001_chat_core.sql"
    , "src/S3/Types.hs"
    , "src/Collector/Infra/Store/RawRepo.hs"
    , "src/Collector/Infra/Store/ConvRepo.hs"
    , "src/Collector/Orchestration/AccountSync.hs"
    , "test/Wd02c.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD02-C baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD02-D" readme) (die "COL-WD02-D already applied in target README.md")
  unless (BS.isInfixOf "COL-WD02-C" readme) (die "Expected COL-WD02-C README; verify baseline checkout")

  minioRelPath <- resolveMinioLocalPath repo
  let stackEdit =
        ( "stack.yaml"
        , [ ( "# extra-deps: []"
            , "extra-deps:\n  - " <> minioRelPath
            )
          ]
        )
      allEdits = stackEdit : baseEdits

  patched <- forM allEdits $ \(p, changes) -> do
    old <- BS.readFile (repo </> p)
    decoded <- either (die . show) pure (E.decodeUtf8' old)
    let normalized = T.replace "\r\n" "\n" decoded
    updated <- foldEdits p normalized changes
    pure (p, Just old, E.encodeUtf8 updated)

  paths <- concat <$> mapM walk ["src", "docs", "test", "ci"]
  copies <- forM paths $ \p -> do
    present <- doesFileExist (repo </> p)
    when present (die ("Unexpected existing file: " ++ p))
    new <- BS.readFile p
    pure (p, Nothing, new)

  let changes = patched ++ copies
  forM_ changes $ \(p, _, _) -> putStrLn p

  when (mode == "--apply") $ do
    forM_ changes $ \(p, old, _) -> do
      present <- doesFileExist (repo </> p)
      now <- if present then Just <$> BS.readFile (repo </> p) else pure Nothing
      unless (now == old) (die ("Destination changed during preflight: " ++ p))

    forM_ changes $ \(p, _, new) -> do
      createDirectoryIfMissing True (takeDirectory (repo </> p))
      BS.writeFile (repo </> p) new

  putStrLn
    ( show (length changes)
        ++ " files "
        ++ if mode == "--apply"
          then "installed; run 'stack build', 'stack test', and 'stack exec -- collector qualify-storage --apply-schema'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es