#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted col-wd02b directory. No Git, DB or network operations.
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
    , [ ( "version:             0.1.2.1"
      , "version:             0.1.2.2"
      )
      , ( "- ci/integrate_02a.hs\n- examples/config.yaml"
      , "- ci/integrate_02a.hs\n- ci/integrate_02b.hs\n- Support/001_chat_core.sql\n- examples/config.yaml"
      )
      ]
    )
  , ( "CHANGELOG.md"
    , [ ( "## Unreleased\n\n## 0.1.2.1 - 2026-12-26"
      , "## Unreleased\n\n## 0.1.2.2 - 2026-12-26\n- COL-WD02-B: Unified multi-vendor PostgreSQL chat schema (Support/001_chat_core.sql), non-alternating ordered message & block domain model, canonical 32-byte SHA-256 content hashing, static DDL contract verifier, and live PostgreSQL catalog qualification gate (qualify-schema).\n\n## 0.1.2.1 - 2026-12-26"
      )
      ]
    )
  , ( "README.md"
    , [ ( "**Development increment: COL-WD02-A — Split Host_A / Host_B collector & Chromium execution (0.1.2.1).**"
      , "**Development increment: COL-WD02-B — Unified multi-vendor chat SQL schema definition (0.1.2.2).**"
      )
      , ( "See [docs/COL-WD01.md](docs/COL-WD01.md) and [docs/COL-WD02A.md](docs/COL-WD02A.md) for architecture, split Host_A/Host_B qualification (`--cdp-host`, `--fixture-host`, `--fixture-port`), and validation details."
      , "4. Apply and qualify the unified PostgreSQL `chat` schema (`Support/001_chat_core.sql`):\n   ```bash\n   stack exec -- collector qualify-schema --offline\n   stack exec -- collector -c examples/config.yaml qualify-schema --apply\n   ```\n\nSee [docs/COL-WD01.md](docs/COL-WD01.md), [docs/COL-WD02A.md](docs/COL-WD02A.md), and [docs/COL-WD02B.md](docs/COL-WD02B.md) for architecture and validation details."
      )
      ]
    )
  , ( "src/DB/Opers.hs"
    , [ ( "{-# LANGUAGE QuasiQuotes #-}\n\nmodule DB.Opers where\n\nimport Data.Int (Int16, Int32, Int64)\nimport Data.Text (Text)\nimport Data.Time (UTCTime)\nimport Data.Vector (Vector)\n\nimport Hasql.Session (Session, statement)\nimport qualified Hasql.TH as TH\n\n{-\n**** Eg:\n-- in general logic:\n  rezB <- use dbPool $ Op.fetchTaxoByLabel (taxoLabel, nodeLabel)\n  case rezB of\n    Left err -> ... (show err)\n    Right taxoOut -> ...\n\n-- id, ownerid\ntype TaxoOut = (Int32, Int32)\nfetchTaxoByLabel :: (Text, Text) -> Session (Maybe TaxoOut)\nfetchTaxoByLabel params =\n  statement params [TH.maybeStatement|\n    select\n      a.id::int4, b.id::int4\n    from taxonomy a\n      join owners b on a.ownerid = b.id\n    where a.label = $2::text\n          and b.internalname = $1::text\n  |]\n-}"
      , "{-# LANGUAGE QuasiQuotes #-}\n\nmodule DB.Opers\n  ( applyRawDdl\n  , inspectChatCatalog\n  ) where\n\nimport Collector.Infra.Store.SchemaSpec\n  ( CatalogSnapshot (..)\n  , InstalledRevision (..)\n  , expectedSchemaName\n  )\nimport Data.ByteString (ByteString)\nimport Data.Int (Int32)\nimport qualified Data.Map.Strict as Map\nimport Data.Maybe (isJust)\nimport qualified Data.Set as Set\nimport Data.Text (Text)\nimport Data.Time (UTCTime)\nimport Data.Vector (Vector)\nimport qualified Data.Vector as V\nimport Hasql.Session (Session, sql, statement)\nimport Hasql.Statement (Statement)\nimport qualified Hasql.TH as TH\n\n-- | Execute a raw multi-statement SQL DDL migration script (such as\n-- @Support/001_chat_core.sql@) idempotently on the active PostgreSQL connection.\napplyRawDdl :: ByteString -> Session ()\napplyRawDdl = sql\n\n-- | Inspect live PostgreSQL @pg_catalog@ metadata for the @chat@ schema so\n-- @collector qualify-schema@ and startup readiness checks can verify every\n-- table, view, column, nullability flag, constraint, index, and revision row.\ninspectChatCatalog :: Session CatalogSnapshot\ninspectChatCatalog = do\n  mbSchema <- statement expectedSchemaName selectSchemaExistsStmt\n  if not (isJust mbSchema)\n    then\n      pure\n        CatalogSnapshot\n          { snapSchemaExists = False\n          , snapTables = Set.empty\n          , snapViews = Set.empty\n          , snapColumns = Map.empty\n          , snapConstraints = Map.empty\n          , snapIndexes = Map.empty\n          , snapRevisions = []\n          }\n    else do\n      relVec <- statement expectedSchemaName selectRelationsStmt\n      colVec <- statement expectedSchemaName selectColumnsStmt\n      conVec <- statement expectedSchemaName selectConstraintsStmt\n      idxVec <- statement expectedSchemaName selectIndexesStmt\n      let relList = V.toList relVec\n          tblSet = Set.fromList [name | (name, kind) <- relList, kind == \"r\"]\n          vwSet = Set.fromList [name | (name, kind) <- relList, kind == \"v\"]\n          colMap =\n            Map.fromList\n              [ ((tbl, col), notNull)\n              | (tbl, col, notNull) <- V.toList colVec\n              ]\n          conMap =\n            Map.fromList\n              [ (conName, (tbl, conType))\n              | (tbl, conName, conType) <- V.toList conVec\n              ]\n          idxMap =\n            Map.fromList\n              [ (idxName, (tbl, isUq))\n              | (tbl, idxName, isUq) <- V.toList idxVec\n              ]\n      revs <-\n        if Set.member \"schema_revision\" tblSet\n          then do\n            revVec <- statement () selectSchemaRevisionsStmt\n            pure\n              [ InstalledRevision\n                  { irCode = code\n                  , irVersion = ver\n                  , irAppliedAt = ts\n                  , irDescription = desc\n                  }\n              | (code, ver, ts, desc) <- V.toList revVec\n              ]\n          else pure []\n      pure\n        CatalogSnapshot\n          { snapSchemaExists = True\n          , snapTables = tblSet\n          , snapViews = vwSet\n          , snapColumns = colMap\n          , snapConstraints = conMap\n          , snapIndexes = idxMap\n          , snapRevisions = revs\n          }\n\nselectSchemaExistsStmt :: Statement Text (Maybe Text)\nselectSchemaExistsStmt =\n  [TH.maybeStatement|\n    select\n      n.nspname :: text\n    from pg_namespace n\n    where n.nspname = $1 :: text\n  |]\n\nselectRelationsStmt :: Statement Text (Vector (Text, Text))\nselectRelationsStmt =\n  [TH.vectorStatement|\n    select\n      c.relname :: text,\n      c.relkind :: text\n    from pg_class c\n      join pg_namespace n on n.oid = c.relnamespace\n    where n.nspname = $1 :: text\n    order by c.relname\n  |]\n\nselectColumnsStmt :: Statement Text (Vector (Text, Text, Bool))\nselectColumnsStmt =\n  [TH.vectorStatement|\n    select\n      c.relname :: text,\n      a.attname :: text,\n      a.attnotnull :: bool\n    from pg_attribute a\n      join pg_class c on c.oid = a.attrelid\n      join pg_namespace n on n.oid = c.relnamespace\n    where n.nspname = $1 :: text\n      and c.relkind = 'r'\n      and a.attnum > 0\n      and a.attisdropped = false\n    order by c.relname, a.attnum\n  |]\n\nselectConstraintsStmt :: Statement Text (Vector (Text, Text, Text))\nselectConstraintsStmt =\n  [TH.vectorStatement|\n    select\n      c.relname :: text,\n      con.conname :: text,\n      con.contype :: text\n    from pg_constraint con\n      join pg_class c on c.oid = con.conrelid\n      join pg_namespace n on n.oid = c.relnamespace\n    where n.nspname = $1 :: text\n    order by c.relname, con.conname\n  |]\n\nselectIndexesStmt :: Statement Text (Vector (Text, Text, Bool))\nselectIndexesStmt =\n  [TH.vectorStatement|\n    select\n      tc.relname :: text,\n      ic.relname :: text,\n      ix.indisunique :: bool\n    from pg_index ix\n      join pg_class tc on tc.oid = ix.indrelid\n      join pg_class ic on ic.oid = ix.indexrelid\n      join pg_namespace n on n.oid = tc.relnamespace\n    where n.nspname = $1 :: text\n    order by tc.relname, ic.relname\n  |]\n\nselectSchemaRevisionsStmt :: Statement () (Vector (Text, Int32, UTCTime, Text))\nselectSchemaRevisionsStmt =\n  [TH.vectorStatement|\n    select\n      r.revision_code :: text,\n      r.schema_version :: int4,\n      r.applied_at :: timestamptz,\n      r.description :: text\n    from chat.schema_revision r\n    order by r.schema_version, r.revision_code\n  |]"
      )
      ]
    )
  , ( "src/Commands.hs"
    , [ ( "  , module Commands.SyncOnce\n  , module Commands.Qualify\n )"
      , "  , module Commands.SyncOnce\n  , module Commands.Qualify\n  , module Commands.QualifySchema\n )"
      )
      , ( "import Commands.SyncOnce\nimport Commands.Qualify"
      , "import Commands.SyncOnce\nimport Commands.Qualify\nimport Commands.QualifySchema"
      )
      ]
    )
  , ( "src/MainLogic.hs"
    , [ ( "            Opt.SyncOnceCmd sOpts -> Cmd.syncOnceCmd sOpts\n            Opt.QualifyCdpCmd qOpts -> Cmd.qualifyCdpCmd qOpts"
      , "            Opt.SyncOnceCmd sOpts -> Cmd.syncOnceCmd sOpts\n            Opt.QualifyCdpCmd qOpts -> Cmd.qualifyCdpCmd qOpts\n            Opt.QualifySchemaCmd qsOpts -> Cmd.qualifySchemaCmd qsOpts"
      )
      ]
    )
  , ( "src/Options/Cli.hs"
    , [ ( "data Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  deriving stock (Show)"
      , "data QualifySchemaCliOpts = QualifySchemaCliOpts {\n    sqlFileQSO :: FilePath\n  , applyDdlQSO :: Bool\n  , offlineOnlyQSO :: Bool\n  }\n  deriving stock (Show)\n\ndata Command =\n  HelpCmd\n  | VersionCmd\n  | DaemonCmd DaemonCliOpts\n  | SyncOnceCmd SyncOnceCliOpts\n  | QualifyCdpCmd QualifyCdpCliOpts\n  | QualifySchemaCmd QualifySchemaCliOpts\n  deriving stock (Show)"
      )
      , ( "      , (\"qualify-cdp\", qualifyCdpOptsP, \"Qualify live Chromium CDP interrogation against an embedded SPA fixture.\")\n      ]"
      , "      , (\"qualify-cdp\", qualifyCdpOptsP, \"Qualify live Chromium CDP interrogation against an embedded SPA fixture.\")\n      , (\"qualify-schema\", qualifySchemaOptsP, \"Verify Support/001_chat_core.sql and live PostgreSQL chat.* catalog.\")\n      ]"
      )
      , ( "      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))"
      , "      <*> optional (option auto (long \"fixture-port\" <> metavar \"PORT\" <> help \"Deterministic TCP port for Host_A fixture server (for firewalls or ssh -R).\"))\n\nqualifySchemaOptsP :: Parser Command\nqualifySchemaOptsP =\n  fmap QualifySchemaCmd $\n    QualifySchemaCliOpts\n      <$> strOption (long \"sql-file\" <> value \"Support/001_chat_core.sql\" <> showDefault <> metavar \"SQLFILE\" <> help \"Path to the COL-WD02-B PostgreSQL DDL script.\")\n      <*> switch (long \"apply\" <> help \"Execute the DDL script idempotently on PostgreSQL before inspecting pg_catalog.\")\n      <*> switch (long \"offline\" <> help \"Verify only the offline SQL DDL contract without connecting to PostgreSQL.\")"
      )
      ]
    )
  , ( "test/Spec.hs"
    , [ ( "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests"
      , "import Test.Hspec (hspec)\nimport qualified Wd01\nimport qualified Wd02a\nimport qualified Wd02b\n\nmain :: IO ()\nmain = hspec $ do\n  Wd01.tests\n  Wd02a.tests\n  Wd02b.tests"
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
    _ -> die "usage: runghc ci/integrate_02b.hs CHECKOUT --check|--apply"

  exists <- doesFileExist "Support/001_chat_core.sql"
  unless exists (die "Run from extracted col-wd02b directory")

  forM_
    [ "app/Main.hs"
    , "package.yaml"
    , "src/Collector/Infra/Browser/Endpoint.hs"
    , "src/DB/Connect.hs"
    , "src/DB/Opers.hs"
    , "test/Wd01.hs"
    , "test/Wd02a.hs"
    ]
    $ \p -> do
      ok <- doesFileExist (repo </> p)
      unless ok (die ("Missing COL-WD02-A baseline file: " ++ p))

  readme <- BS.readFile (repo </> "README.md")
  when (BS.isInfixOf "COL-WD02-B" readme) (die "COL-WD02-B already applied in target README.md")
  unless (BS.isInfixOf "COL-WD02-A" readme) (die "Expected COL-WD02-A README; verify baseline checkout")

  patched <- forM edits $ \(p, changes) -> do
    old <- BS.readFile (repo </> p)
    decoded <- either (die . show) pure (E.decodeUtf8' old)
    let normalized = T.replace "\r\n" "\n" decoded
    updated <- foldEdits p normalized changes
    pure (p, Just old, E.encodeUtf8 updated)

  paths <- concat <$> mapM walk ["Support", "src", "docs", "test", "ci"]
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
          then "installed; run 'stack build', 'stack test', and 'stack exec -- collector qualify-schema --apply'"
          else "planned; no files changed"
    )
  where
    foldEdits _ body [] = pure body
    foldEdits path body (e : es) = applyEdit path body e >>= \b -> foldEdits path b es
