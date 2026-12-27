#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd04 directory. No Git, DB or network operations.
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
    , [ ( "version:             0.1.3.0"
      , "version:             0.1.4.0"
      )
      , ( "- ci/integrate_03.hs\n- Support/001_chat_core.sql"
      , "- ci/integrate_03.hs\n- ci/integrate_04.hs\n- Support/001_chat_core.sql"
      )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.3.0 - 2026-12-27"
      , "## Unreleased\n\n## 0.1.4.0 - 2026-12-27\n- COL-WD04: OpenAI ChatGPT end-to-end incremental ingestion (V1 mapping & V2 paginated FollowConv wire parser, active-branch DAG linearizer, heterogeneous multimodal/thoughts/code/tool block mapping, zero-navigation remote update_time watermark skip, branch_switched delta archival, and live 3-pass qualify-openai gate).\n\n## 0.1.3.0 - 2026-12-27"
      )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD03 — Google Search AI Mode end-to-end incremental ingestion (0.1.3.0).**"
      , "**Development increment: COL-WD04 — OpenAI ChatGPT end-to-end incremental ingestion (0.1.4.0).**"
      )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD03.md](docs/COL-WD03.md) for architecture and validation details."
      , "8. Qualify OpenAI ChatGPT extraction, watermark skipping, and branch-switch archival:\n   ```bash\n   stack exec -- collector -c examples/config.yaml qualify-openai --apply-schema\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD04.md](docs/COL-WD04.md) for architecture and validation details."
      )
      ]
    )
  , ( "src/Collector/Infra/Store/Statements.hs"
    , [ ( "  , selectKnownThreadIdsByAccountStmt\n  , selectConversationOverviewsStmt"
      , "  , selectKnownThreadIdsByAccountStmt\n  , selectKnownThreadWatermarksByAccountStmt\n  , selectConversationOverviewsStmt"
      )
      , ( "selectConversationOverviewsStmt :: Statement () (Vector ConvOverviewTuple)"
      , "selectKnownThreadWatermarksByAccountStmt :: Statement Int64 (Vector (Text, Maybe UTCTime))\nselectKnownThreadWatermarksByAccountStmt =\n  [TH.vectorStatement|\n    select\n      c.vendor_thread_id :: text,\n      c.remote_updated_at :: timestamptz?\n    from chat.conversation c\n    where c.account_fk = $1 :: int8\n  |]\n\nselectConversationOverviewsStmt :: Statement () (Vector ConvOverviewTuple)"
      )
      ]
    )
  , ( "src/Collector/Infra/Store/ConvRepo.hs"
    , [ ( "  , listKnownThreadIdsByAccount\n  , listConversationOverviews"
      , "  , listKnownThreadIdsByAccount\n  , listKnownThreadWatermarksByAccount\n  , listConversationOverviews"
      )
      , ( "listConversationOverviews ::"
      , "listKnownThreadWatermarksByAccount :: Pool -> Int64 -> IO (Either StoreError (Map.Map Text (Maybe UTCTime)))\nlistKnownThreadWatermarksByAccount pool accountUid = do\n  eiVec <- use pool (Ses.statement accountUid St.selectKnownThreadWatermarksByAccountStmt)\n  pure $ case eiVec of\n    Left uErr -> Left (fromUsage uErr)\n    Right vec -> Right (Map.fromList (V.toList vec))\n\nlistConversationOverviews ::"
      )
      ]
    )
  , ( "src/Collector/Test/FixtureServer.hs"
    , [ ( "  , fixtureApp\n  , expectedFixtureConversationId\n  ) where"
      , "  , fixtureApp\n  , expectedFixtureConversationId\n  , expectedOaiThread1Uuid\n  , expectedOaiThread2Uuid\n  ) where"
      )
      , ( "expectedFixtureConversationId :: Text\nexpectedFixtureConversationId = \"conv-wd01-001\""
      , "expectedFixtureConversationId :: Text\nexpectedFixtureConversationId = \"conv-wd01-001\"\n\nexpectedOaiThread1Uuid :: Text\nexpectedOaiThread1Uuid = \"11111111-4444-4bbb-8ccc-000000000001\"\n\nexpectedOaiThread2Uuid :: Text\nexpectedOaiThread2Uuid = \"22222222-4444-4bbb-8ccc-000000000002\""
      )
      , ( "    [\"async\", \"folif\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 aiModeFolifWireHtml))"
      , "    [\"async\", \"folif\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 aiModeFolifWireHtml))\n    [\"openai\", \"app\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 openAiAppHtml))\n    [\"c\", convUuid] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 (openAiThreadPageHtml convUuid)))\n    [\"backend-api\", \"conversations\"] -> do\n      rev <- atomically (readTVar revVar)\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          (openAiConversationsListJson rev)\n    [\"backend-api\", \"conversation\", convUuid] -> do\n      rev <- atomically (readTVar revVar)\n      let bodyJson =\n            if convUuid == expectedOaiThread2Uuid\n              then openAiThread2V2Json\n              else openAiThread1V1Json rev\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          bodyJson"
      )
      , ( "aiModeFolifWireHtml :: Text\naiModeFolifWireHtml =\n  \")]}'\\n<div data-scope-id='turn' jsuid='aim_t1'><div class='Zkbeff' data-subtree='aimc'><div data-container-id='main-col'><p>Collector persists an <strong>ordered sequence</strong> of typed message blocks.</p></div></div></div>\""
      , "aiModeFolifWireHtml :: Text\naiModeFolifWireHtml =\n  \")]}'\\n<div data-scope-id='turn' jsuid='aim_t1'><div class='Zkbeff' data-subtree='aimc'><div data-container-id='main-col'><p>Collector persists an <strong>ordered sequence</strong> of typed message blocks.</p></div></div></div>\"\n\nopenAiAppHtml :: Text\nopenAiAppHtml =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>ChatGPT Fixture</title></head>\"\n    , \"<body>\"\n    , \"  <main id='oai-root'><p>Loading ChatGPT sidebar...</p></main>\"\n    , \"  <script>\"\n    , \"    (async () => {\"\n    , \"      const res = await fetch('/backend-api/conversations?offset=0&limit=50&order=updated');\"\n    , \"      const data = await res.json();\"\n    , \"      document.getElementById('oai-root').textContent = 'Loaded ' + (data.items ? data.items.length : 0) + ' conversations';\"\n    , \"    })();\"\n    , \"  </script>\"\n    , \"</body>\"\n    , \"</html>\"\n    ]\n\nopenAiThreadPageHtml :: Text -> Text\nopenAiThreadPageHtml convUuid =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>ChatGPT Thread Fixture</title></head>\"\n    , \"<body>\"\n    , \"  <main id='oai-thread'><p>Loading conversation...</p></main>\"\n    , \"  <script>\"\n    , \"    (async () => {\"\n    , \"      const res = await fetch('/backend-api/conversation/\" <> convUuid <> \"');\"\n    , \"      const data = await res.json();\"\n    , \"      document.getElementById('oai-thread').textContent = data.title || 'Loaded';\"\n    , \"    })();\"\n    , \"  </script>\"\n    , \"</body>\"\n    , \"</html>\"\n    ]\n\nopenAiConversationsListJson :: Int -> BL.ByteString\nopenAiConversationsListJson rev =\n  let t1Update :: Double\n      t1Update = if rev >= 2 then 1766700900.0 else 1766700500.0\n   in encode $\n        object\n          [ \"items\"\n              .= [ object\n                     [ \"id\" .= expectedOaiThread1Uuid\n                     , \"title\" .= (\"OpenAI V1 Branched Analysis\" :: Text)\n                     , \"create_time\" .= (1766700000.0 :: Double)\n                     , \"update_time\" .= t1Update\n                     ]\n                 , object\n                     [ \"id\" .= expectedOaiThread2Uuid\n                     , \"title\" .= (\"OpenAI V2 Code Review\" :: Text)\n                     , \"create_time\" .= (1766700100.0 :: Double)\n                     , \"update_time\" .= (1766700200.0 :: Double)\n                     ]\n                 ]\n          , \"total\" .= (2 :: Int)\n          , \"limit\" .= (50 :: Int)\n          , \"offset\" .= (0 :: Int)\n          ]\n\nopenAiThread1V1Json :: Int -> BL.ByteString\nopenAiThread1V1Json rev =\n  let activeLeaf :: Text\n      activeLeaf = if rev >= 2 then \"a1-regenerated\" else \"a1-final\"\n      updTime :: Double\n      updTime = if rev >= 2 then 1766700900.0 else 1766700500.0\n   in encode $\n        object\n          [ \"conversation_id\" .= expectedOaiThread1Uuid\n          , \"title\" .= (\"OpenAI V1 Branched Analysis\" :: Text)\n          , \"create_time\" .= (1766700000.0 :: Double)\n          , \"update_time\" .= updTime\n          , \"current_node\" .= activeLeaf\n          , \"default_model_slug\" .= (\"gpt-5\" :: Text)\n          , \"mapping\"\n              .= object\n                [ \"root\"\n                    .= object\n                      [ \"id\" .= (\"root\" :: Text)\n                      , \"parent\" .= (Nothing :: Maybe Text)\n                      , \"children\" .= ([\"u1\"] :: [Text])\n                      ]\n                , \"u1\"\n                    .= object\n                      [ \"id\" .= (\"u1\" :: Text)\n                      , \"parent\" .= (\"root\" :: Text)\n                      , \"children\" .= ([\"a1-think\", \"a1-regenerated\"] :: [Text])\n                      , \"message\"\n                          .= object\n                            [ \"id\" .= (\"u1\" :: Text)\n                            , \"author\" .= object [\"role\" .= (\"user\" :: Text)]\n                            , \"create_time\" .= (1766700010.0 :: Double)\n                            , \"content\" .= object [\"content_type\" .= (\"text\" :: Text), \"parts\" .= ([\"Compute quarterly metrics\"] :: [Text])]\n                            ]\n                      ]\n                , \"a1-think\"\n                    .= object\n                      [ \"id\" .= (\"a1-think\" :: Text)\n                      , \"parent\" .= (\"u1\" :: Text)\n                      , \"children\" .= ([\"t1-exec\"] :: [Text])\n                      , \"message\"\n                          .= object\n                            [ \"id\" .= (\"a1-think\" :: Text)\n                            , \"author\" .= object [\"role\" .= (\"assistant\" :: Text)]\n                            , \"create_time\" .= (1766700020.0 :: Double)\n                            , \"content\"\n                                .= object\n                                  [ \"content_type\" .= (\"thoughts\" :: Text)\n                                  , \"source_analysis_msg_id\" .= (\"u1\" :: Text)\n                                  , \"thoughts\"\n                                      .= [ object\n                                             [ \"summary\" .= (\"Planning calculation\" :: Text)\n                                             , \"content\" .= (\"Running aggregation script.\" :: Text)\n                                             , \"chunks\" .= ([] :: [Text])\n                                             , \"finished\" .= True\n                                             ]\n                                         ]\n                                  ]\n                            ]\n                      ]\n                , \"t1-exec\"\n                    .= object\n                      [ \"id\" .= (\"t1-exec\" :: Text)\n                      , \"parent\" .= (\"a1-think\" :: Text)\n                      , \"children\" .= ([\"a1-final\"] :: [Text])\n                      , \"message\"\n                          .= object\n                            [ \"id\" .= (\"t1-exec\" :: Text)\n                            , \"author\" .= object [\"role\" .= (\"tool\" :: Text), \"name\" .= (\"python\" :: Text)]\n                            , \"create_time\" .= (1766700025.0 :: Double)\n                            , \"content\" .= object [\"content_type\" .= (\"execution_output\" :: Text), \"text\" .= (\"Q4=128.4\" :: Text)]\n                            ]\n                      ]\n                , \"a1-final\"\n                    .= object\n                      [ \"id\" .= (\"a1-final\" :: Text)\n                      , \"parent\" .= (\"t1-exec\" :: Text)\n                      , \"children\" .= ([] :: [Text])\n                      , \"message\"\n                          .= object\n                            [ \"id\" .= (\"a1-final\" :: Text)\n                            , \"author\" .= object [\"role\" .= (\"assistant\" :: Text)]\n                            , \"create_time\" .= (1766700030.0 :: Double)\n                            , \"content\"\n                                .= object\n                                  [ \"content_type\" .= (\"multimodal_text\" :: Text)\n                                  , \"parts\"\n                                      .= [ object\n                                             [ \"content_type\" .= (\"image_asset_pointer\" :: Text)\n                                             , \"asset_pointer\" .= (\"file-service://chart-q4\" :: Text)\n                                             ]\n                                         ]\n                                  ]\n                            ]\n                      ]\n                , \"a1-regenerated\"\n                    .= object\n                      [ \"id\" .= (\"a1-regenerated\" :: Text)\n                      , \"parent\" .= (\"u1\" :: Text)\n                      , \"children\" .= ([] :: [Text])\n                      , \"message\"\n                          .= object\n                            [ \"id\" .= (\"a1-regenerated\" :: Text)\n                            , \"author\" .= object [\"role\" .= (\"assistant\" :: Text)]\n                            , \"create_time\" .= (1766700890.0 :: Double)\n                            , \"content\" .= object [\"content_type\" .= (\"text\" :: Text), \"parts\" .= ([\"Regenerated Q4 summary: 128.4.\"] :: [Text])]\n                            ]\n                      ]\n                ]\n          ]\n\nopenAiThread2V2Json :: BL.ByteString\nopenAiThread2V2Json =\n  encode $\n    object\n      [ \"conversation_id\" .= expectedOaiThread2Uuid\n      , \"title\" .= (\"OpenAI V2 Code Review\" :: Text)\n      , \"create_time\" .= (1766700100.0 :: Double)\n      , \"update_time\" .= (1766700200.0 :: Double)\n      , \"current_node\" .= (\"v2-m2\" :: Text)\n      , \"page_info\" .= object [\"has_previous_page\" .= False, \"has_next_page\" .= False]\n      , \"messages\"\n          .= [ object\n                 [ \"id\" .= (\"v2-m1\" :: Text)\n                 , \"author\" .= object [\"role\" .= (\"user\" :: Text)]\n                 , \"create_time\" .= (1766700110.0 :: Double)\n                 , \"content\" .= object [\"content_type\" .= (\"text\" :: Text), \"parts\" .= ([\"Review Hasql pool config\"] :: [Text])]\n                 , \"metadata\" .= object []\n                 ]\n             , object\n                 [ \"id\" .= (\"v2-m2\" :: Text)\n                 , \"author\" .= object [\"role\" .= (\"assistant\" :: Text)]\n                 , \"create_time\" .= (1766700190.0 :: Double)\n                 , \"content\" .= object [\"content_type\" .= (\"text\" :: Text), \"parts\" .= ([\"Use Pc.idlenessTimeout for idle connections.\"] :: [Text])]\n                 , \"metadata\" .= object [\"parent_id\" .= (\"v2-m1\" :: Text)]\n                 ]\n             ]\n      ]"
      )
      ]
    )
  , ( "src/Collector/Orchestration/AccountSync.hs"
    , [ ( "import Collector.Vendors.Google.AiMode.Sync\n  ( AiModeAccountRun (..)\n  , syncAiModeAccount\n  )"
      , "import Collector.Vendors.Google.AiMode.Sync\n  ( AiModeAccountRun (..)\n  , syncAiModeAccount\n  )\nimport Collector.Vendors.OpenAI.ChatGPT.Sync\n  ( OpenAiAccountRun (..)\n  , syncOpenAiAccount\n  )"
      )
      , ( "            Right aiRun -> do\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk aiRun.amarCounts aiRun.amarFirstNonFatalError\n              pure (AccountSyncBatchOk acct aiRun.amarCounts)\n  | otherwise = do"
      , "            Right aiRun -> do\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk aiRun.amarCounts aiRun.amarFirstNonFatalError\n              pure (AccountSyncBatchOk acct aiRun.amarCounts)\n  | acct.carVendor == OpenAiChatGpt = do\n      startedAt <- getCurrentTime\n      eiRunUid <- startSyncRun pool acct.carUid startedAt\n      case eiRunUid of\n        Left stErr ->\n          pure (AccountSyncFailed acct (renderStoreError stErr))\n        Right runUid -> do\n          h <-\n            case mbHandle of\n              Just existing -> pure existing\n              Nothing -> newDaemonHandle\n          eiRun <- syncOpenAiAccount h pool baseBrowserCfg mbS3Conn pacingMs acct\n          finishedAt <- getCurrentTime\n          case eiRun of\n            Left (SyncAuthRequired _ reason) -> do\n              _ <- recordAccountPollFailure pool acct.carUid AcctAuthRequired reason finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeAuthRequired zeroSyncRunCounts (Just reason)\n              pure (AccountSyncFailed acct (\"AUTH REQUIRED: \" <> reason))\n            Left syncErr -> do\n              let errTxt = renderSyncError syncErr\n                  runOutcome =\n                    case syncErr of\n                      SyncCdpError _ -> OutcomeCdpError\n                      SyncAuthRequired _ _ -> OutcomeAuthRequired\n                      SyncDriverError _ _ -> OutcomeDriverError\n              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt\n              _ <- finishSyncRun pool runUid finishedAt runOutcome zeroSyncRunCounts (Just errTxt)\n              pure (AccountSyncFailed acct errTxt)\n            Right oaiRun -> do\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk oaiRun.oaarCounts oaiRun.oaarFirstNonFatalError\n              pure (AccountSyncBatchOk acct oaiRun.oaarCounts)\n  | otherwise = do"
      )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.QualifyStorage\n  , module Commands.QualifyAiMode\n )"
      , "  , module Commands.QualifyStorage\n  , module Commands.QualifyAiMode\n  , module Commands.QualifyOpenAi\n )"
      )
      , ( "import Commands.QualifyStorage\nimport Commands.QualifyAiMode"
      , "import Commands.QualifyStorage\nimport Commands.QualifyAiMode\nimport Commands.QualifyOpenAi"
      )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.QualifyStorageCmd qstOpts -> Cmd.qualifyStorageCmd qstOpts\n            Opt.QualifyAiModeCmd qaOpts -> Cmd.qualifyAiModeCmd qaOpts"
      , "            Opt.QualifyStorageCmd qstOpts -> Cmd.qualifyStorageCmd qstOpts\n            Opt.QualifyAiModeCmd qaOpts -> Cmd.qualifyAiModeCmd qaOpts\n            Opt.QualifyOpenAiCmd qoOpts -> Cmd.qualifyOpenAiCmd qoOpts"
      )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "  | QualifyStorageCmd QualifyStorageCliOpts\n  | QualifyAiModeCmd QualifyAiModeCliOpts\n  deriving stock (Show)"
      , "  | QualifyStorageCmd QualifyStorageCliOpts\n  | QualifyAiModeCmd QualifyAiModeCliOpts\n  | QualifyOpenAiCmd QualifyOpenAiCliOpts\n  deriving stock (Show)\n\ndata QualifyOpenAiCliOpts = QualifyOpenAiCliOpts {\n    jsonFileQOAI :: Maybe FilePath\n  , sqlFileQOAI :: FilePath\n  , applySchemaQOAI :: Bool\n  , skipS3QOAI :: Bool\n  , cdpHostQOAI :: Maybe Text\n  , cdpPortQOAI :: Maybe Int\n  , autoLaunchQOAI :: Bool\n  , fixtureHostQOAI :: Maybe Text\n  , fixtureBindQOAI :: Maybe Text\n  , fixturePortQOAI :: Maybe Int\n  }\n  deriving stock (Show)"
      )
      , ( "      , (\"qualify-aimode\", qualifyAiModeOptsP, \"Qualify Google Search AI Mode extraction, S3 archival, and incremental updates.\")\n      ]"
      , "      , (\"qualify-aimode\", qualifyAiModeOptsP, \"Qualify Google Search AI Mode extraction, S3 archival, and incremental updates.\")\n      , (\"qualify-openai\", qualifyOpenAiOptsP, \"Qualify OpenAI ChatGPT extraction, watermark skipping, and branch-switch archival.\")\n      ]"
      )
      , ( "      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL AI Mode qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      , "      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL AI Mode qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))\n\nqualifyOpenAiOptsP :: Parser Command\nqualifyOpenAiOptsP =\n  fmap QualifyOpenAiCmd $\n    QualifyOpenAiCliOpts\n      <$> optional (strOption (long \"json\" <> metavar \"FILE\" <> help \"Offline mode: verify decoding against a single OpenAI conversation JSON or conversations.json export.\"))\n      <*> strOption (long \"sql-file\" <> value \"Support/001_chat_core.sql\" <> showDefault <> metavar \"SQLFILE\" <> help \"Path to Support/001_chat_core.sql when --apply-schema is used.\")\n      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running live qualification.\")\n      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL OpenAI qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import qualified Wd03\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests\n  Wd03.tests"
      , "import qualified Wd03\nimport qualified Wd04\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests\n  Wd03.tests\n  Wd04.tests"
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
    _ -> die "usage: runghc ci/integrate_04.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/Collector/Vendors/OpenAI/ChatGPT/Linearizer.hs"
  unless exists (die "Run from extracted col-wd04 directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "Support/001_chat_core.sql"
    , "src/Collector/Vendors/Google/AiMode/Sync.hs"
    , "src/Collector/Infra/Store/ConvRepo.hs"
    , "src/Collector/Orchestration/AccountSync.hs"
    , "test/Wd03.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD03 baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD04" readme) (die "COL-WD04 already applied in target README.md")
  unless (BS.isInfixOf "COL-WD03" readme) (die "Expected COL-WD03 README; verify baseline checkout")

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
          then "installed; run 'stack build', 'stack test', and 'stack exec -- collector qualify-openai --apply-schema'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
