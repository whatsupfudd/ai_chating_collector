#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd05 directory. No Git, DB or network operations.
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
    , [ ( "version:             0.1.4.0"
      , "version:             0.1.5.0"
      )
      , ( "- ci/integrate_04.hs\n- Support/001_chat_core.sql"
      , "- ci/integrate_04.hs\n- ci/integrate_05.hs\n- Support/001_chat_core.sql"
      )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.4.0 - 2026-12-27"
      , "## Unreleased\n\n## 0.1.5.0 - 2026-12-27\n- COL-WD05: Anthropic Claude end-to-end incremental ingestion (organization & chat_conversations discovery, sentinel root UUID normalization, branched chat_messages tree linearizer, thinking/Artifact/tool/attachment block mapping, S3 CaptureClaudeJson archival, zero-navigation ISO updated_at skip, and live 3-pass qualify-claude gate).\n\n## 0.1.4.0 - 2026-12-27"
      )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD04 — OpenAI ChatGPT end-to-end incremental ingestion (0.1.4.0).**"
      , "**Development increment: COL-WD05 — Anthropic Claude end-to-end incremental ingestion (0.1.5.0).**"
      )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD04.md](docs/COL-WD04.md) for architecture and validation details."
      , "9. Qualify Anthropic Claude extraction, ISO watermark skipping, and branch-switch archival:\n   ```bash\n   stack exec -- collector -c examples/config.yaml qualify-claude --apply-schema\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD05.md](docs/COL-WD05.md) for architecture and validation details."
      )
      ]
    )
  , ( "src/Collector/Test/FixtureServer.hs"
    , [ ( "  , expectedOaiThread1Uuid\n  , expectedOaiThread2Uuid\n  ) where"
      , "  , expectedOaiThread1Uuid\n  , expectedOaiThread2Uuid\n  , expectedClaudeOrgUuid\n  , expectedClaudeThread1Uuid\n  , expectedClaudeThread2Uuid\n  ) where"
      )
      , ( "expectedOaiThread2Uuid :: Text\nexpectedOaiThread2Uuid = \"22222222-4444-4bbb-8ccc-000000000002\""
      , "expectedOaiThread2Uuid :: Text\nexpectedOaiThread2Uuid = \"22222222-4444-4bbb-8ccc-000000000002\"\n\nexpectedClaudeOrgUuid :: Text\nexpectedClaudeOrgUuid = \"org-0000-4444-8888-000000000001\"\n\nexpectedClaudeThread1Uuid :: Text\nexpectedClaudeThread1Uuid = \"aaaaaaaa-4444-4bbb-8ccc-000000000001\"\n\nexpectedClaudeThread2Uuid :: Text\nexpectedClaudeThread2Uuid = \"bbbbbbbb-4444-4bbb-8ccc-000000000002\""
      )
      , ( "    [\"backend-api\", \"conversation\", convUuid] -> do\n      rev <- atomically (readTVar revVar)\n      let bodyJson =\n            if convUuid == expectedOaiThread2Uuid\n              then openAiThread2V2Json\n              else openAiThread1V1Json rev\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          bodyJson"
      , "    [\"backend-api\", \"conversation\", convUuid] -> do\n      rev <- atomically (readTVar revVar)\n      let bodyJson =\n            if convUuid == expectedOaiThread2Uuid\n              then openAiThread2V2Json\n              else openAiThread1V1Json rev\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          bodyJson\n    [\"claude\", \"app\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 claudeAppHtml))\n    [\"chat\", convUuid] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"text/html; charset=utf-8\")]\n          (BL.fromStrict (TE.encodeUtf8 (claudeThreadPageHtml convUuid)))\n    [\"api\", \"organizations\"] ->\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          (encode [object [\"uuid\" .= expectedClaudeOrgUuid, \"name\" .= (\"FUDD Org\" :: Text)]])\n    [\"api\", \"organizations\", _orgId, \"chat_conversations\"] -> do\n      rev <- atomically (readTVar revVar)\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          (claudeConversationsListJson rev)\n    [\"api\", \"organizations\", _orgId, \"chat_conversations\", convUuid] -> do\n      rev <- atomically (readTVar revVar)\n      let bodyJson =\n            if convUuid == expectedClaudeThread2Uuid\n              then claudeThread2Json\n              else claudeThread1Json rev\n      respond $\n        responseLBS\n          status200\n          [(hContentType, \"application/json; charset=utf-8\")]\n          bodyJson"
      )
      , ( "                 , \"content\" .= object [\"content_type\" .= (\"text\" :: Text), \"parts\" .= ([\"Use Pc.idlenessTimeout for idle connections.\"] :: [Text])]\n                 , \"metadata\" .= object [\"parent_id\" .= (\"v2-m1\" :: Text)]\n                 ]\n             ]\n      ]"
      , "                 , \"content\" .= object [\"content_type\" .= (\"text\" :: Text), \"parts\" .= ([\"Use Pc.idlenessTimeout for idle connections.\"] :: [Text])]\n                 , \"metadata\" .= object [\"parent_id\" .= (\"v2-m1\" :: Text)]\n                 ]\n             ]\n      ]\n\nclaudeAppHtml :: Text\nclaudeAppHtml =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>Claude Fixture</title></head>\"\n    , \"<body>\"\n    , \"  <main id='claude-root'><p>Loading Claude organizations...</p></main>\"\n    , \"  <script>\"\n    , \"    (async () => {\"\n    , \"      const orgRes = await fetch('/api/organizations');\"\n    , \"      const orgs = await orgRes.json();\"\n    , \"      const orgId = orgs[0].uuid;\"\n    , \"      const listRes = await fetch('/api/organizations/' + orgId + '/chat_conversations');\"\n    , \"      const items = await listRes.json();\"\n    , \"      document.getElementById('claude-root').textContent = 'Loaded ' + items.length + ' Claude threads';\"\n    , \"    })();\"\n    , \"  </script>\"\n    , \"</body>\"\n    , \"</html>\"\n    ]\n\nclaudeThreadPageHtml :: Text -> Text\nclaudeThreadPageHtml convUuid =\n  T.unlines\n    [ \"<!DOCTYPE html>\"\n    , \"<html>\"\n    , \"<head><meta charset='utf-8'><title>Claude Thread Fixture</title></head>\"\n    , \"<body>\"\n    , \"  <main id='claude-thread'><p>Loading Claude thread...</p></main>\"\n    , \"  <script>\"\n    , \"    (async () => {\"\n    , \"      const res = await fetch('/api/organizations/\" <> expectedClaudeOrgUuid <> \"/chat_conversations/\" <> convUuid <> \"?tree=True&rendering_mode=messages&render_all_tools=true');\"\n    , \"      const data = await res.json();\"\n    , \"      document.getElementById('claude-thread').textContent = data.name || 'Loaded';\"\n    , \"    })();\"\n    , \"  </script>\"\n    , \"</body>\"\n    , \"</html>\"\n    ]\n\nclaudeConversationsListJson :: Int -> BL.ByteString\nclaudeConversationsListJson rev =\n  let t1Updated :: Text\n      t1Updated = if rev >= 2 then \"2026-12-27T10:15:00Z\" else \"2026-12-27T10:05:00Z\"\n   in encode\n        [ object\n            [ \"uuid\" .= expectedClaudeThread1Uuid\n            , \"name\" .= (\"Claude Artifact & Branching Test\" :: Text)\n            , \"created_at\" .= (\"2026-12-27T10:00:00Z\" :: Text)\n            , \"updated_at\" .= t1Updated\n            ]\n        , object\n            [ \"uuid\" .= expectedClaudeThread2Uuid\n            , \"name\" .= (\"Claude Unchanged Thread\" :: Text)\n            , \"created_at\" .= (\"2026-12-27T09:00:00Z\" :: Text)\n            , \"updated_at\" .= (\"2026-12-27T09:02:00Z\" :: Text)\n            ]\n        ]\n\nclaudeThread1Json :: Int -> BL.ByteString\nclaudeThread1Json rev =\n  let activeLeaf :: Text\n      activeLeaf = if rev >= 2 then \"cl-m2-retry\" else \"cl-m2-orig\"\n      updAt :: Text\n      updAt = if rev >= 2 then \"2026-12-27T10:15:00Z\" else \"2026-12-27T10:05:00Z\"\n   in encode $\n        object\n          [ \"uuid\" .= expectedClaudeThread1Uuid\n          , \"name\" .= (\"Claude Artifact & Branching Test\" :: Text)\n          , \"created_at\" .= (\"2026-12-27T10:00:00Z\" :: Text)\n          , \"updated_at\" .= updAt\n          , \"current_leaf_message_uuid\" .= activeLeaf\n          , \"chat_messages\"\n              .= [ object\n                     [ \"uuid\" .= (\"cl-m1\" :: Text)\n                     , \"parent_message_uuid\" .= (\"00000000-0000-4000-8000-000000000000\" :: Text)\n                     , \"sender\" .= (\"human\" :: Text)\n                     , \"text\" .= (\"Generate a PostgreSQL view artifact for collector.\" :: Text)\n                     , \"created_at\" .= (\"2026-12-27T10:00:05Z\" :: Text)\n                     , \"updated_at\" .= (\"2026-12-27T10:00:05Z\" :: Text)\n                     , \"attachments\"\n                         .= [ object\n                                [ \"file_name\" .= (\"schema_notes.txt\" :: Text)\n                                , \"file_type\" .= (\"text/plain\" :: Text)\n                                , \"file_size\" .= (42 :: Int)\n                                , \"extracted_content\" .= (\"Use chat.v_conversation_overview\" :: Text)\n                                ]\n                            ]\n                     ]\n                 , object\n                     [ \"uuid\" .= (\"cl-m2-orig\" :: Text)\n                     , \"parent_message_uuid\" .= (\"cl-m1\" :: Text)\n                     , \"sender\" .= (\"assistant\" :: Text)\n                     , \"text\" .= (\"\" :: Text)\n                     , \"created_at\" .= (\"2026-12-27T10:01:00Z\" :: Text)\n                     , \"updated_at\" .= (\"2026-12-27T10:01:00Z\" :: Text)\n                     , \"content\"\n                         .= [ object\n                                [ \"type\" .= (\"thinking\" :: Text)\n                                , \"summary\" .= (\"Designing overview SQL\" :: Text)\n                                , \"thinking\" .= (\"Joining chat.conversation with chat.account.\" :: Text)\n                                ]\n                            , object\n                                [ \"type\" .= (\"tool_use\" :: Text)\n                                , \"id\" .= (\"tu-art-1\" :: Text)\n                                , \"name\" .= (\"artifacts\" :: Text)\n                                , \"input\"\n                                    .= object\n                                      [ \"id\" .= (\"overview-sql\" :: Text)\n                                      , \"title\" .= (\"Overview View SQL\" :: Text)\n                                      , \"language\" .= (\"sql\" :: Text)\n                                      , \"type\" .= (\"application/vnd.ant.code\" :: Text)\n                                      , \"content\" .= (\"CREATE VIEW chat.v_overview AS SELECT * FROM chat.conversation;\" :: Text)\n                                      ]\n                                ]\n                            , object\n                                [ \"type\" .= (\"text\" :: Text)\n                                , \"text\" .= (\"Created the overview SQL artifact.\" :: Text)\n                                ]\n                            ]\n                     ]\n                 , object\n                     [ \"uuid\" .= (\"cl-m2-retry\" :: Text)\n                     , \"parent_message_uuid\" .= (\"cl-m1\" :: Text)\n                     , \"sender\" .= (\"assistant\" :: Text)\n                     , \"text\" .= (\"Regenerated concise SQL view response.\" :: Text)\n                     , \"created_at\" .= (\"2026-12-27T10:14:55Z\" :: Text)\n                     , \"updated_at\" .= (\"2026-12-27T10:14:55Z\" :: Text)\n                     ]\n                 ]\n          ]\n\nclaudeThread2Json :: BL.ByteString\nclaudeThread2Json =\n  encode $\n    object\n      [ \"uuid\" .= expectedClaudeThread2Uuid\n      , \"name\" .= (\"Claude Unchanged Thread\" :: Text)\n      , \"created_at\" .= (\"2026-12-27T09:00:00Z\" :: Text)\n      , \"updated_at\" .= (\"2026-12-27T09:02:00Z\" :: Text)\n      , \"current_leaf_message_uuid\" .= (\"cl2-m2\" :: Text)\n      , \"chat_messages\"\n          .= [ object\n                 [ \"uuid\" .= (\"cl2-m1\" :: Text)\n                 , \"parent_message_uuid\" .= (\"00000000-0000-4000-8000-000000000000\" :: Text)\n                 , \"sender\" .= (\"human\" :: Text)\n                 , \"text\" .= (\"Quick check\" :: Text)\n                 , \"created_at\" .= (\"2026-12-27T09:00:10Z\" :: Text)\n                 ]\n             , object\n                 [ \"uuid\" .= (\"cl2-m2\" :: Text)\n                 , \"parent_message_uuid\" .= (\"cl2-m1\" :: Text)\n                 , \"sender\" .= (\"assistant\" :: Text)\n                 , \"text\" .= (\"All systems nominal.\" :: Text)\n                 , \"created_at\" .= (\"2026-12-27T09:01:50Z\" :: Text)\n                 ]\n             ]\n      ]"
      )
      ]
    )
  , ( "src/Collector/Orchestration/AccountSync.hs"
    , [ ( "import Collector.Vendors.OpenAI.ChatGPT.Sync\n  ( OpenAiAccountRun (..)\n  , syncOpenAiAccount\n  )"
      , "import Collector.Vendors.Anthropic.Claude.Sync\n  ( ClaudeAccountRun (..)\n  , syncClaudeAccount\n  )\nimport Collector.Vendors.OpenAI.ChatGPT.Sync\n  ( OpenAiAccountRun (..)\n  , syncOpenAiAccount\n  )"
      )
      , ( "            Right oaiRun -> do\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk oaiRun.oaarCounts oaiRun.oaarFirstNonFatalError\n              pure (AccountSyncBatchOk acct oaiRun.oaarCounts)\n  | otherwise = do"
      , "            Right oaiRun -> do\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk oaiRun.oaarCounts oaiRun.oaarFirstNonFatalError\n              pure (AccountSyncBatchOk acct oaiRun.oaarCounts)\n  | acct.carVendor == AnthropicClaude = do\n      startedAt <- getCurrentTime\n      eiRunUid <- startSyncRun pool acct.carUid startedAt\n      case eiRunUid of\n        Left stErr ->\n          pure (AccountSyncFailed acct (renderStoreError stErr))\n        Right runUid -> do\n          h <-\n            case mbHandle of\n              Just existing -> pure existing\n              Nothing -> newDaemonHandle\n          eiRun <- syncClaudeAccount h pool baseBrowserCfg mbS3Conn pacingMs acct\n          finishedAt <- getCurrentTime\n          case eiRun of\n            Left (SyncAuthRequired _ reason) -> do\n              _ <- recordAccountPollFailure pool acct.carUid AcctAuthRequired reason finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeAuthRequired zeroSyncRunCounts (Just reason)\n              pure (AccountSyncFailed acct (\"AUTH REQUIRED: \" <> reason))\n            Left syncErr -> do\n              let errTxt = renderSyncError syncErr\n                  runOutcome =\n                    case syncErr of\n                      SyncCdpError _ -> OutcomeCdpError\n                      SyncAuthRequired _ _ -> OutcomeAuthRequired\n                      SyncDriverError _ _ -> OutcomeDriverError\n              _ <- recordAccountPollFailure pool acct.carUid acct.carAuthStatus errTxt finishedAt\n              _ <- finishSyncRun pool runUid finishedAt runOutcome zeroSyncRunCounts (Just errTxt)\n              pure (AccountSyncFailed acct errTxt)\n            Right clRun -> do\n              _ <- recordAccountPollOk pool acct.carUid finishedAt\n              _ <- finishSyncRun pool runUid finishedAt OutcomeOk clRun.carCounts clRun.carFirstNonFatalError\n              pure (AccountSyncBatchOk acct clRun.carCounts)\n  | otherwise = do"
      )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.QualifyAiMode\n  , module Commands.QualifyOpenAi\n )"
      , "  , module Commands.QualifyAiMode\n  , module Commands.QualifyOpenAi\n  , module Commands.QualifyClaude\n )"
      )
      , ( "import Commands.QualifyAiMode\nimport Commands.QualifyOpenAi"
      , "import Commands.QualifyAiMode\nimport Commands.QualifyOpenAi\nimport Commands.QualifyClaude"
      )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.QualifyAiModeCmd qaOpts -> Cmd.qualifyAiModeCmd qaOpts\n            Opt.QualifyOpenAiCmd qoOpts -> Cmd.qualifyOpenAiCmd qoOpts"
      , "            Opt.QualifyAiModeCmd qaOpts -> Cmd.qualifyAiModeCmd qaOpts\n            Opt.QualifyOpenAiCmd qoOpts -> Cmd.qualifyOpenAiCmd qoOpts\n            Opt.QualifyClaudeCmd qclOpts -> Cmd.qualifyClaudeCmd qclOpts"
      )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "  | QualifyAiModeCmd QualifyAiModeCliOpts\n  | QualifyOpenAiCmd QualifyOpenAiCliOpts\n  deriving stock (Show)"
      , "  | QualifyAiModeCmd QualifyAiModeCliOpts\n  | QualifyOpenAiCmd QualifyOpenAiCliOpts\n  | QualifyClaudeCmd QualifyClaudeCliOpts\n  deriving stock (Show)\n\ndata QualifyClaudeCliOpts = QualifyClaudeCliOpts {\n    jsonFileQCL :: Maybe FilePath\n  , sqlFileQCL :: FilePath\n  , applySchemaQCL :: Bool\n  , skipS3QCL :: Bool\n  , cdpHostQCL :: Maybe Text\n  , cdpPortQCL :: Maybe Int\n  , autoLaunchQCL :: Bool\n  , fixtureHostQCL :: Maybe Text\n  , fixtureBindQCL :: Maybe Text\n  , fixturePortQCL :: Maybe Int\n  }\n  deriving stock (Show)"
      )
      , ( "      , (\"qualify-openai\", qualifyOpenAiOptsP, \"Qualify OpenAI ChatGPT extraction, watermark skipping, and branch-switch archival.\")\n      ]"
      , "      , (\"qualify-openai\", qualifyOpenAiOptsP, \"Qualify OpenAI ChatGPT extraction, watermark skipping, and branch-switch archival.\")\n      , (\"qualify-claude\", qualifyClaudeOptsP, \"Qualify Anthropic Claude extraction, ISO watermark skipping, and branch-switch archival.\")\n      ]"
      )
      , ( "      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL OpenAI qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      , "      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL OpenAI qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))\n\nqualifyClaudeOptsP :: Parser Command\nqualifyClaudeOptsP =\n  fmap QualifyClaudeCmd $\n    QualifyClaudeCliOpts\n      <$> optional (strOption (long \"json\" <> metavar \"FILE\" <> help \"Offline mode: verify decoding against a single Claude thread JSON or conversations.json export.\"))\n      <*> strOption (long \"sql-file\" <> value \"Support/001_chat_core.sql\" <> showDefault <> metavar \"SQLFILE\" <> help \"Path to Support/001_chat_core.sql when --apply-schema is used.\")\n      <*> switch (long \"apply-schema\" <> help \"Apply Support/001_chat_core.sql idempotently before running live qualification.\")\n      <*> switch (long \"skip-s3\" <> help \"Run live CDP -> PostgreSQL Claude qualification without S3 uploads.\")\n      <*> optional (strOption (long \"cdp-host\" <> metavar \"HOST\" <> help \"Override Chromium remote debugging host (Host_B IP or hostname).\"))\n      <*> optional (option auto (long \"cdp-port\" <> metavar \"PORT\" <> help \"Override Chromium remote debugging port.\"))\n      <*> switch (long \"auto-launch\" <> help \"Spawn Chromium automatically if local CDP port is not listening.\")\n      <*> optional (strOption (long \"fixture-host\" <> metavar \"HOST\" <> help \"Host_A IP/hostname advertised to remote Chromium on Host_B.\"))\n      <*> optional (strOption (long \"fixture-bind\" <> metavar \"ADDR\" <> help \"Local interface address for Host_A fixture server (e.g. 0.0.0.0).\"))\n      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import qualified Wd04\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests\n  Wd03.tests\n  Wd04.tests"
      , "import qualified Wd04\nimport qualified Wd05\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests\n  Wd02c.tests\n  Wd02d.tests\n  Wd03.tests\n  Wd04.tests\n  Wd05.tests"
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
    _ -> die "usage: runghc ci/integrate_05.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "src/Collector/Vendors/Anthropic/Claude/Linearizer.hs"
  unless exists (die "Run from extracted col-wd05 directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "Support/001_chat_core.sql"
    , "src/Collector/Vendors/OpenAI/ChatGPT/Sync.hs"
    , "src/Collector/Infra/Store/ConvRepo.hs"
    , "src/Collector/Orchestration/AccountSync.hs"
    , "test/Wd04.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD04 baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD05" readme) (die "COL-WD05 already applied in target README.md")
  unless (BS.isInfixOf "COL-WD04" readme) (die "Expected COL-WD04 README; verify baseline checkout")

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
          then "installed; run 'stack build', 'stack test', and 'stack exec -- collector qualify-claude --apply-schema'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
