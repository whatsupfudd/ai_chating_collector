#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd03 directory. No Git, DB or network operations.
module Main where

import Control.Monad (forM, forM_, unless, when)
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

edits :: [(FilePath, [(T.Text, T.Text)])]
edits =
  [ ( "package.yaml"
    , [ ( "version:             0.1.2.4"
      , "version:             0.1.3.0"
      )
      , ( "- ci/integrate_02d.hs\n- Support/001_chat_core.sql"
      , "- ci/integrate_02d.hs\n- ci/integrate_03.hs\n- Support/001_chat_core.sql"
      )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.2.4 - 2026-12-27"
      , "## Unreleased\n\n## 0.1.3.0 - 2026-12-27\n- COL-WD03: Google Search AI Mode end-to-end ingestion (recovered HTML/wire/GFM/LaTeX engine from single/Logic/Ingest.hs, Chromium sidebar discovery & wire+DOM capture, content-addressed S3 raw .ndjson archival, structured BlockSources extraction, top-K + unseen incremental sync, and live 3-pass qualify-aimode gate).\n\n## 0.1.2.4 - 2026-12-27"
      )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD02-D — S3 raw vault (minio-hs) & dual-store PostgreSQL/S3 integration (0.1.2.4).**"
      , "**Development increment: COL-WD03 — Google Search AI Mode end-to-end incremental ingestion (0.1.3.0).**"
      )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md), [docs/COL-WD02A.md](docs/COL-WD02A.md), [docs/COL-WD02B.md](docs/COL-WD02B.md), [docs/COL-WD02C.md](docs/COL-WD02C.md), and [docs/COL-WD02D.md](docs/COL-WD02D.md) for architecture and validation details."
      , "7. Qualify Google Search AI Mode extraction, S3 archival, and incremental updates:\n   ```bash\n   stack exec -- collector -c examples/config.yaml qualify-aimode --apply-schema\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD03.md](docs/COL-WD03.md) for architecture and validation details."
      )
      ]
    )
  , ( "src/Collector/Infra/Store/Statements.hs"
    , [ ( "  , selectConversationOverviewsStmt\n  , selectConversationOverviewsByAccountStmt"
      , "  , selectKnownThreadIdsByAccountStmt\n  , selectConversationOverviewsStmt\n  , selectConversationOverviewsByAccountStmt"
      )
      , ( "selectConversationOverviewsStmt :: Statement () (Vector ConvOverviewTuple)"
      , "selectKnownThreadIdsByAccountStmt :: Statement Int64 (Vector Text)\nselectKnownThreadIdsByAccountStmt =\n  [TH.vectorStatement|\n    select\n      c.vendor_thread_id :: text\n    from chat.conversation c\n    where c.account_fk = $1 :: int8\n  |]\n\nselectConversationOverviewsStmt :: Statement () (Vector ConvOverviewTuple)"
      )
      ]
    )
  , ( "src/Collector/Infra/Store/ConvRepo.hs"
    , [ ( "  , loadConversationByUid\n  , listConversationOverviews"
      , "  , loadConversationByUid\n  , listKnownThreadIdsByAccount\n  , listConversationOverviews"
      )
      , ( "import qualified Data.Map.Strict as Map\nimport Data.Text (Text)"
      , "import qualified Data.Map.Strict as Map\nimport Data.Set (Set)\nimport qualified Data.Set as Set\nimport Data.Text (Text)"
      )
      , ( "listConversationOverviews ::"
      , "listKnownThreadIdsByAccount :: Pool -> Int64 -> IO (Either StoreError (Set Text))\nlistKnownThreadIdsByAccount pool accountUid = do\n  eiVec <- use pool (Ses.statement accountUid St.selectKnownThreadIdsByAccountStmt)\n  pure $ case eiVec of\n    Left uErr -> Left (fromUsage uErr)\n    Right vec -> Right (Set.fromList (V.toList vec))\n\nlistConversationOverviews ::"
      )
      ]
    )
  , ( "src/Collector/Test/FixtureServer.hs"
    , [ ( "module Collector.Test.FixtureServer\n  ( FixtureEndpoint (..)\n  , withFixtureServerPlan\n  , withFixtureServer\n  , fixtureApp\n  , expectedFixtureConversationId\n  ) where"
      , "module Collector.Test.FixtureServer\n  ( FixtureEndpoint (..)\n  , withFixtureServerPlan\n  , withAiModeFixtureServerPlan\n  , withFixtureServer\n  , fixtureApp\n  , expectedFixtureConversationId\n  ) where"
      )
      , ( "import Collector.Infra.Browser.Endpoint (FixturePlan (..), formatUrlHost)\nimport Control.Concurrent.Async (withAsync)"
      , "import Collector.Infra.Browser.Endpoint (FixturePlan (..), formatUrlHost)\nimport Control.Concurrent.Async (withAsync)\nimport Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar)"
      )
      , ( "import Network.Wai (Application, pathInfo, responseLBS)"
      , "import Network.Wai (Application, pathInfo, queryString, responseLBS)"
      )
      , ( "withFixtureServerPlan :: FixturePlan -> (FixtureEndpoint -> IO a) -> IO a\nwithFixtureServerPlan plan action =\n  Cexc.bracket openFixtureSocket closeFixtureSocket $ \\(sock, actualPort) -> do\n    let baseUrl =\n          \"http://\"\n            <> formatUrlHost plan.fpAdvertisedHost\n            <> \":\"\n            <> T.pack (show actualPort)\n        endpoint =\n          FixtureEndpoint\n            { feBindHost = plan.fpBindHost\n            , feAdvertisedHost = plan.fpAdvertisedHost\n            , fePort = actualPort\n            , feBaseUrl = baseUrl\n            }\n    withAsync (Warp.runSettingsSocket Warp.defaultSettings sock fixtureApp) $ \\_ ->\n      action endpoint"
      , "withFixtureServerPlan :: FixturePlan -> (FixtureEndpoint -> IO a) -> IO a\nwithFixtureServerPlan plan action = do\n  revVar <- newTVarIO (1 :: Int)\n  withAiModeFixtureServerPlan revVar plan action\n\nwithAiModeFixtureServerPlan :: TVar Int -> FixturePlan -> (FixtureEndpoint -> IO a) -> IO a\nwithAiModeFixtureServerPlan revVar plan action =\n  Cexc.bracket openFixtureSocket closeFixtureSocket $ \\(sock, actualPort) -> do\n    let baseUrl =\n          \"http://\"\n            <> formatUrlHost plan.fpAdvertisedHost\n            <> \":\"\n            <> T.pack (show actualPort)\n        endpoint =\n          FixtureEndpoint\n            { feBindHost = plan.fpBindHost\n            , feAdvertisedHost = plan.fpAdvertisedHost\n            , fePort = actualPort\n            , feBaseUrl = baseUrl\n            }\n    withAsync (Warp.runSettingsSocket Warp.defaultSettings sock (fixtureAppWithRev revVar)) $ \\_ ->\n      action endpoint"
      )
      , ( "fixtureApp :: Application\nfixtureApp req respond ="
      , "fixtureApp :: Application\nfixtureApp req respond = do\n  revVar <- newTVarIO (1 :: Int)\n  fixtureAppWithRev revVar req respond\n\nfixtureAppWithRev :: TVar Int -> Application\nfixtureAppWithRev revVar req respond ="
      )
      , ( "    [\"auth-wall\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 authWallHtml))"
      , "    [\"auth-wall\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 authWallHtml))\n    [\"aimode\", \"history\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 aiModeHistoryHtml))\n    [\"search\"] -> do\n      rev <- atomically (readTVar revVar)\n      let isThreadB = lookup \"mstk\" (queryString req) == Just (Just \"wd03-thread-b\")\n          pageHtml =\n            if isThreadB\n              then aiModeThreadBHtml\n              else aiModeThreadAHtml rev\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 pageHtml))\n    [\"async\", \"folif\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 aiModeFolifWireHtml))"
      )
      , ( "authWallHtml :: Text\nauthWallHtml =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>Just a moment...</title></head>\"\n    , \"<body><div id='challenge-running'>Verify you are human</div></body>\"\n    , \"</html>\"\n    ]"
      , "authWallHtml :: Text\nauthWallHtml =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>Just a moment...</title></head>\"\n    , \"<body><div id='challenge-running'>Verify you are human</div></body>\"\n    , \"</html>\"\n    ]\n\naiModeHistoryHtml :: Text\naiModeHistoryHtml =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>Google AI Mode History Fixture</title></head>\"\n    , \"<body>\"\n    , \"  <nav role='navigation'>\"\n    , \"    <a href='/search?udm=50&q=haskell+collector&mstk=wd03-thread-a'>Haskell Collector Architecture</a>\"\n    , \"    <a href='/search?udm=50&q=s3+vault&mstk=wd03-thread-b'>S3 Raw Vault Deduplication</a>\"\n    , \"  </nav>\"\n    , \"  <main id='rcnt'><p>Select a thread from history.</p></main>\"\n    , \"</body>\"\n    , \"</html>\"\n    ]\n\naiModeThreadAHtml :: Int -> Text\naiModeThreadAHtml rev =\n  T.unlines\n    ( [ \"<!DOCTYPE html>\"\n      , \"<html>\"\n      , \"<head><meta charset='utf-8'><title>Haskell Collector Architecture - Google Search</title></head>\"\n      , \"<body>\"\n      , \"  <main id='rcnt'>\"\n      , \"    <div data-scope-id='turn' jsuid='aim_t1'>\"\n      , \"      <div jsname='y5v2y'>How does the Collector store conversations?</div>\"\n      , \"      <div class='Zkbeff' data-subtree='aimc'>\"\n      , \"        <div data-container-id='main-col'>\"\n      , \"          <p>Collector persists an <strong>ordered sequence</strong> of typed message blocks.</p>\"\n      , \"          <table><tr><th>Layer</th><th>Store</th></tr><tr><td>Raw</td><td>S3</td></tr><tr><td>Structured</td><td>PostgreSQL</td></tr></table>\"\n      , \"          <pre><code class='language-haskell'>upsertConversation pool acctUid mbRaw conv</code></pre>\"\n      , \"        </div>\"\n      , \"        <div data-container-id='rhs-col'>\"\n      , \"          <div data-crb-el='kXllB'><a href='https://whatsupfudd.com/' aria-label='FUDD Platform'>FUDD</a></div>\"\n      , \"        </div>\"\n      , \"      </div>\"\n      , \"    </div>\"\n      ]\n        <> ( if rev >= 2\n              then\n                [ \"    <div data-scope-id='turn' jsuid='aim_t2'>\"\n                , \"      <div jsname='y5v2y'>How are incremental updates handled?</div>\"\n                , \"      <div class='Zkbeff' data-subtree='aimc'>\"\n                , \"        <div data-container-id='main-col'>\"\n                , \"          <p>Unchanged prefix messages keep their exact UUIDs while new turns append cleanly.</p>\"\n                , \"        </div>\"\n                , \"      </div>\"\n                , \"    </div>\"\n                ]\n              else []\n           )\n        <> [ \"  </main>\"\n           , \"  <script>fetch('/async/folif?udm=50&mstk=wd03-thread-a').catch(() => {});</script>\"\n           , \"</body>\"\n           , \"</html>\"\n           ]\n    )\n\naiModeThreadBHtml :: Text\naiModeThreadBHtml =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>S3 Raw Vault Deduplication - Google Search</title></head>\"\n    , \"<body>\"\n    , \"  <main id='rcnt'>\"\n    , \"    <div data-scope-id='turn' jsuid='aim_b1'>\"\n    , \"      <div jsname='y5v2y'>How does S3 deduplication work?</div>\"\n    , \"      <div class='Zkbeff' data-subtree='aimc'>\"\n    , \"        <div data-container-id='main-col'>\"\n    , \"          <p>Raw payloads are hashed with <code>SHA-256</code> before upload.</p>\"\n    , \"        </div>\"\n    , \"      </div>\"\n    , \"    </div>\"\n    , \"  </main>\"\n    , \"</body>\"\n    , \"</html>\"\n    ]\n\naiModeFolifWireHtml :: Text\naiModeFolifWireHtml =\n  \")]}'\\n<div data-scope-id='turn' jsuid='aim_t1'><div class='Zkbeff' data-subtree='aimc'><div data-container-id='main-col'><p>Collector persists an <strong>ordered sequence</strong> of typed message blocks.</p></div></div></div>\""
      )
      ]
    )
  , ( "src/Collector/Orchestration/AccountSync.hs"
    , [ ( "import Collector.Orchestration.DaemonLoop\n  ( DaemonHandle (..)\n  , computeCycleDelayMs\n  , isShutdownRequested\n  , sleepInterruptibleMs\n  )"
      , "import Collector.Orchestration.DaemonLoop\n  ( DaemonHandle (..)\n  , computeCycleDelayMs\n  , isShutdownRequested\n  , newDaemonHandle\n  , sleepInterruptibleMs\n  )\nimport Collector.Vendors.Google.AiMode.Sync\n  ( AiModeAccountRun (..)\n  , syncAiModeAccount\n  )"
      )
      , ( "data AccountSyncSummary\n  = AccountSyncOk ChatAccountRow UpsertReport (Maybe VaultReceipt)\n  | AccountSyncFailed ChatAccountRow Text\n  deriving stock (Eq, Show)"
      , "data AccountSyncSummary\n  = AccountSyncOk ChatAccountRow UpsertReport (Maybe VaultReceipt)\n  | AccountSyncBatchOk ChatAccountRow SyncRunCounts\n  | AccountSyncFailed ChatAccountRow Text\n  deriving stock (Eq, Show)"
      )
      , ( "syncRegisteredAccount ::\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  (VendorId -> VendorDriver) ->\n  ChatAccountRow ->\n  IO AccountSyncSummary\nsyncRegisteredAccount pool baseBrowserCfg mbS3Conn resolveDriver acct = do"
      , "syncRegisteredAccount ::\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  (VendorId -> VendorDriver) ->\n  ChatAccountRow ->\n  IO AccountSyncSummary\nsyncRegisteredAccount pool baseBrowserCfg mbS3Conn resolveDriver acct =\n  syncRegisteredAccountWithPacing Nothing pool baseBrowserCfg mbS3Conn 1500 resolveDriver acct\n\nsyncRegisteredAccountWithPacing ::\n  Maybe DaemonHandle ->\n  Pool ->\n  BrowserConfig ->\n  Maybe S3Conn ->\n  Int ->\n  (VendorId -> VendorDriver) ->\n  ChatAccountRow ->\n  IO AccountSyncSummary\nsyncRegisteredAccountWithPacing mbHandle pool baseBrowserCfg mbS3Conn pacingMs resolveDriver acct\n  | acct.carVendor == GoogleAiMode = do\n      startedAt <- getCurrentTime\n      eiRunUid <- startSyncRun pool acct.carUid startedAt\n      case eiRunUid of\n        Left stErr ->\n          pure (AccountSyncFailed acct (renderStoreError stErr))\n        Right runUid -> do\n          h <-\n            case mbHandle of\n              Just existing -> pure existing\n              Nothing -> newDaemonHandle\n          eiRun <- syncAiModeAccount h pool baseBrowserCfg mbS3Conn pacingMs acct\n          finishedAt <- getCurrentTime\n          case eiRun of\n            Left (SyncAuthRequired _ reason) -> do\n              _ <- recordAccountPollFailure pool acct.carUid AcctAuthRequired reason finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeAuthRequired zeroSyncRunCounts (Just reason)\n              pure (AccountSyncFailed acct (\"AUTH REQUIRED: \" <> reason))\n            Left syncErr -> do\n              let errTxt = renderSyncError syncErr\n                  runOutcome =\n                    case syncErr of\n                      SyncCdpError _ -> OutcomeCdpError\n                      SyncAuthRequired _ _ -> OutcomeAuthRequired\n                      SyncDriverError _ _ -> OutcomeDriverError\n              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt\n              _ <- finishSyncRun pool runUid finishedAt runOutcome zeroSyncRunCounts (Just errTxt)\n              pure (AccountSyncFailed acct errTxt)\n            Right aiRun -> do\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk aiRun.amarCounts aiRun.amarFirstNonFatalError\n              pure (AccountSyncBatchOk acct aiRun.amarCounts)\n  | otherwise = do"
      )
      , ( "          summary <- syncRegisteredAccount pool browserCfg mbS3Conn resolveDriver acct"
      , "          summary <- syncRegisteredAccountWithPacing (Just handle) pool browserCfg mbS3Conn pacingMs resolveDriver acct"
      )
      , ( "    AccountSyncFailed acct reason ->"
      , "    AccountSyncBatchOk acct counts ->\n      \"[OK] account=\"\n        <> acct.carLabel\n        <> \" (\"\n        <> vendorSlug acct.carVendor\n        <> \", uid=\"\n        <> T.pack (show acct.carUid)\n        <> \") discovered=\"\n        <> T.pack (show counts.srcDiscovered)\n        <> \" inserted=\"\n        <> T.pack (show counts.srcInserted)\n        <> \" updated=\"\n        <> T.pack (show counts.srcUpdated)\n        <> \" skipped=\"\n        <> T.pack (show counts.srcSkipped)\n    AccountSyncFailed acct reason ->"
      )
      ]
    )
  , ( "src/Commands/SyncOnce.hs"
    , [ ( "let anyFailed = any (\\s -> case s of AccountSyncFailed _ _ -> True; AccountSyncOk {} -> False) summaries"
      , "let anyFailed = any (\\s -> case s of AccountSyncFailed _ _ -> True; AccountSyncOk {} -> False; AccountSyncBatchOk {} -> False) summaries"
      )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.QualifyDb\n  , module Commands.QualifyStorage\n )"
      , "  , module Commands.QualifyDb\n  , module Commands.QualifyStorage\n  , module Commands.QualifyAiMode\n )"
      )
      , ( "import Commands.QualifyDb\nimport Commands.QualifyStorage"
      , "import Commands.QualifyDb\nimport Commands.QualifyStorage\nimport Commands.QualifyAiMode"
      )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.QualifyDbCmd qdOpts -> Cmd.qualifyDbCmd qdOpts\n            Opt.QualifyStorageCmd qstOpts -> Cmd.qualifyStorageCmd qstOpts"
      , "            Opt.QualifyDbCmd qdOpts -> Cmd.qualifyDbCmd qdOpts\n            Opt.QualifyStorageCmd qstOpts -> Cmd.qualifyStorageCmd qstOpts\n            Opt.QualifyAiModeCmd qaOpts -> Cmd.qualifyAiModeCmd qaOpts"
      )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "data Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  | QualifySchemaCmd QualifySchemaCliOpts\n  | AccountCmd AccountSubCmd\n  | QualifyDbCmd QualifyDbCliOpts\n  | QualifyStorageCmd QualifyStorageCliOpts\n  deriving stock (Show)"
      , "data QualifyAiModeCliOpts = QualifyAiModeCliOpts {\n    ndjsonFileQAO :: Maybe FilePath\n  , sqlFileQAO :: FilePath\n  , applySchemaQAO :: Bool\n  , skipS3QAO :: Bool\n  , cdpHostQAO :: Maybe Text\n  , cdpPortQAO :: Maybe Int\n  , autoLaunchQAO :: Bool\n  , fixtureHostQAO :: Maybe Text\n  , fixtureBindQAO :: Maybe Text\n  , fixturePortQAO :: Maybe Int\n  }\n  deriving stock (Show)\n\ndata Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  | QualifySchemaCmd QualifySchemaCliOpts\n  | AccountCmd AccountSubCmd\n  | QualifyDbCmd QualifyDbCliOpts\n  | QualifyStorageCmd QualifyStorageCliOpts\n  | QualifyAiModeCmd QualifyAiModeCliOpts\n  deriving stock (Show)"
      )
      , ( "      , (\"qualify-storage\", qualifyStorageOptsP, \"Qualify minio-hs S3 raw vault, SHA-256 deduplication, and dual S3/PostgreSQL persistence.\")\n      ]"
      , "      , (\"qualify-storage\", qualifyStorageOptsP, \"Qualify minio-hs S3 raw vault, SHA-256 deduplication, and dual S3/PostgreSQL persistence.\")\n      , (\"qualify-aimode\", qualifyAiModeOptsP, \"Qualify Google Search AI Mode extraction, S3 archival, and incremental updates.\")\n      ]"
      )
      , ( "      <*> switch (long \"skip-cdp\" <> help \"Qualify S3 + PostgreSQL vault and deduplication without requiring a live Chromium CDP target.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      , "      <*> switch (long \"skip-cdp\" <> help \"Qualify S3 + PostgreSQL vault and deduplication without requiring a live Chromium CDP target.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))\n\nqualifyAiModeOptsP :: Parser Command\nqualifyAiModeOptsP =\n  fmap QualifyAiModeCmd $\n    QualifyAiModeCliOpts\n      <$> optional (strOption (long \"ndjson\" <> metavar \"FILE\" <> help \"Offline mode: verify decoding against a captured AI Mode .ndjson file.\"))\n      <*> strOption (long \"sql-file\" <> value \"Support/001_chat_core.sql\" <> showDefault <> metavar \"SQLFILE\" <> help \"Path to Support/001_chat_core.sql when --apply-schema is used.\")\n      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running live qualification.\")\n      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL AI Mode qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\nimport qualified Wd02b\nimport qualified Wd02c\nimport qualified Wd02d\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests"
      , "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\nimport qualified Wd02b\nimport qualified Wd02c\nimport qualified Wd02d\nimport qualified Wd03\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests\n  Wd03.tests"
      )
      ]
    )
  ]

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
    _ -> die "usage: runghc ci/integrate_03.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/Collector/Vendors/Google/AiMode/Decoder.hs"
  unless exists (die "Run from extracted col-wd03 directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "Support/001_chat_core.sql"
    , "src/S3/S3Ops.hs"
    , "src/Collector/Infra/Store/RawVault.hs"
    , "src/Collector/Infra/Store/ConvRepo.hs"
    , "src/Collector/Orchestration/AccountSync.hs"
    , "test/Wd02d.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD02-D baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD03" readme) (die "COL-WD03 already applied in target README.md")
  unless (BS.isInfixOf "COL-WD02-D" readme) (die "Expected COL-WD02-D README; verify baseline checkout")

  patched <- forM edits $ \(p, changes) -> do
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
          then "installed; run 'stack build', 'stack test', and 'stack exec -- collector qualify-aimode --apply-schema'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
