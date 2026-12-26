{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
module Collector.Infra.Store.SchemaSpec
  ( ColumnSpec (..)
  , TableSpec (..)
  , CatalogSnapshot (..)
  , InstalledRevision (..)
  , defaultCoreSqlPath
  , expectedSchemaName
  , expectedRevisionCode
  , expectedSchemaVersion
  , expectedTables
  , expectedViews
  , expectedConstraints
  , expectedIndexes
  , verifyDdlScript
  , verifyCatalogSnapshot
  ) where

import Collector.Core.Model
  ( accountAuthStateToText
  , allAccountAuthStates
  , allArchiveReasons
  , allBlockKinds
  , allMessageRoles
  , allRawCaptureKinds
  , allSyncRunOutcomes
  , archiveReasonToText
  , blockKindToText
  , messageRoleToText
  , rawCaptureKindToText
  , syncRunOutcomeToText
  )
import Collector.Core.Types (VendorId (..), vendorSlug)
import Data.Char (isAlphaNum, isSpace)
import Data.Int (Int32)
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)

data ColumnSpec = ColumnSpec
  { csName :: Text
  , csNotNull :: Bool
  }
  deriving stock (Eq, Show)

data TableSpec = TableSpec
  { tsName :: Text
  , tsColumns :: [ColumnSpec]
  }
  deriving stock (Eq, Show)

data InstalledRevision = InstalledRevision
  { irCode :: Text
  , irVersion :: Int32
  , irAppliedAt :: UTCTime
  , irDescription :: Text
  }
  deriving stock (Eq, Show)

data CatalogSnapshot = CatalogSnapshot
  { snapSchemaExists :: Bool
  , snapTables :: Set Text
  , snapViews :: Set Text
  , snapColumns :: Map (Text, Text) Bool
  , snapConstraints :: Map Text (Text, Text) -- conName -> (tableName, conType: p/u/f/c)
  , snapIndexes :: Map Text (Text, Bool)     -- indexName -> (tableName, isUnique)
  , snapRevisions :: [InstalledRevision]
  }
  deriving stock (Eq, Show)

defaultCoreSqlPath :: FilePath
defaultCoreSqlPath = "Support/001_chat_core.sql"

expectedSchemaName :: Text
expectedSchemaName = "chat"

expectedRevisionCode :: Text
expectedRevisionCode = "COL-WD02-B"

expectedSchemaVersion :: Int32
expectedSchemaVersion = 1

expectedViews :: [Text]
expectedViews = ["v_conversation_overview"]

expectedTables :: [TableSpec]
expectedTables =
  [ TableSpec
      "schema_revision"
      [ ColumnSpec "revision_code" True
      , ColumnSpec "schema_version" True
      , ColumnSpec "applied_at" True
      , ColumnSpec "description" True
      ]
  , TableSpec
      "account"
      [ ColumnSpec "uid" True
      , ColumnSpec "eid" True
      , ColumnSpec "vendor" True
      , ColumnSpec "label" True
      , ColumnSpec "profile_locator" True
      , ColumnSpec "entry_url" True
      , ColumnSpec "wire_pattern" False
      , ColumnSpec "dom_selector" True
      , ColumnSpec "poll_interval_sec" True
      , ColumnSpec "top_k_recent" True
      , ColumnSpec "enabled" True
      , ColumnSpec "auth_status" True
      , ColumnSpec "account_meta" True
      , ColumnSpec "last_polled_at" False
      , ColumnSpec "last_succeeded_at" False
      , ColumnSpec "last_error" False
      , ColumnSpec "created_at" True
      , ColumnSpec "updated_at" True
      ]
  , TableSpec
      "raw_object"
      [ ColumnSpec "uid" True
      , ColumnSpec "eid" True
      , ColumnSpec "account_fk" True
      , ColumnSpec "vendor_thread_id" False
      , ColumnSpec "capture_kind" True
      , ColumnSpec "content_type" True
      , ColumnSpec "s3_bucket" True
      , ColumnSpec "s3_key" True
      , ColumnSpec "sha256" True
      , ColumnSpec "byte_size" True
      , ColumnSpec "captured_at" True
      ]
  , TableSpec
      "conversation"
      [ ColumnSpec "uid" True
      , ColumnSpec "eid" True
      , ColumnSpec "account_fk" True
      , ColumnSpec "vendor" True
      , ColumnSpec "vendor_thread_id" True
      , ColumnSpec "source_url" True
      , ColumnSpec "title" True
      , ColumnSpec "remote_created_at" False
      , ColumnSpec "remote_updated_at" False
      , ColumnSpec "active_leaf_vendor_id" False
      , ColumnSpec "content_sha256" True
      , ColumnSpec "message_count" True
      , ColumnSpec "conversation_meta" True
      , ColumnSpec "latest_raw_fk" False
      , ColumnSpec "first_ingested_at" True
      , ColumnSpec "last_synced_at" True
      ]
  , TableSpec
      "conversation_previous"
      [ ColumnSpec "uid" True
      , ColumnSpec "conversation_fk" True
      , ColumnSpec "prior_title" True
      , ColumnSpec "prior_remote_updated_at" False
      , ColumnSpec "prior_active_leaf_vendor_id" False
      , ColumnSpec "prior_content_sha256" True
      , ColumnSpec "prior_message_count" True
      , ColumnSpec "prior_raw_fk" False
      , ColumnSpec "superseded_at" True
      ]
  , TableSpec
      "message"
      [ ColumnSpec "uid" True
      , ColumnSpec "eid" True
      , ColumnSpec "conversation_fk" True
      , ColumnSpec "seq_no" True
      , ColumnSpec "vendor_msg_id" False
      , ColumnSpec "vendor_parent_id" False
      , ColumnSpec "role" True
      , ColumnSpec "author_name" False
      , ColumnSpec "remote_created_at" False
      , ColumnSpec "remote_updated_at" False
      , ColumnSpec "is_complete" True
      , ColumnSpec "msg_sha256" True
      , ColumnSpec "vendor_meta" True
      , ColumnSpec "raw_object_fk" False
      , ColumnSpec "ingested_at" True
      ]
  , TableSpec
      "message_block"
      [ ColumnSpec "uid" True
      , ColumnSpec "eid" True
      , ColumnSpec "message_fk" True
      , ColumnSpec "block_seq" True
      , ColumnSpec "block_kind" True
      , ColumnSpec "language" False
      , ColumnSpec "title" False
      , ColumnSpec "body_text" True
      , ColumnSpec "structured_payload" True
      , ColumnSpec "block_sha256" True
      ]
  , TableSpec
      "message_previous"
      [ ColumnSpec "uid" True
      , ColumnSpec "conversation_fk" True
      , ColumnSpec "prior_message_eid" True
      , ColumnSpec "prior_seq_no" True
      , ColumnSpec "vendor_msg_id" False
      , ColumnSpec "vendor_parent_id" False
      , ColumnSpec "role" True
      , ColumnSpec "author_name" False
      , ColumnSpec "remote_created_at" False
      , ColumnSpec "remote_updated_at" False
      , ColumnSpec "was_complete" True
      , ColumnSpec "msg_sha256" True
      , ColumnSpec "vendor_meta" True
      , ColumnSpec "archived_blocks" True
      , ColumnSpec "raw_object_fk" False
      , ColumnSpec "archive_reason" True
      , ColumnSpec "superseded_at" True
      ]
  , TableSpec
      "sync_run"
      [ ColumnSpec "uid" True
      , ColumnSpec "account_fk" True
      , ColumnSpec "started_at" True
      , ColumnSpec "finished_at" False
      , ColumnSpec "outcome" True
      , ColumnSpec "threads_discovered" True
      , ColumnSpec "threads_skipped" True
      , ColumnSpec "threads_inserted" True
      , ColumnSpec "threads_updated" True
      , ColumnSpec "error_detail" False
      ]
  ]

-- | Expected named constraints: (constraintName, tableName, pgConType)
-- where pgConType is "p" (PRIMARY KEY), "u" (UNIQUE), "f" (FOREIGN KEY), or "c" (CHECK).
expectedConstraints :: [(Text, Text, Text)]
expectedConstraints =
  [ ("schema_revision_pkey", "schema_revision", "p")
  , ("schema_revision_version_chk", "schema_revision", "c")
  , ("account_pkey", "account", "p")
  , ("account_eid_uq", "account", "u")
  , ("account_vendor_label_uq", "account", "u")
  , ("account_vendor_chk", "account", "c")
  , ("account_auth_status_chk", "account", "c")
  , ("account_poll_interval_chk", "account", "c")
  , ("account_top_k_chk", "account", "c")
  , ("raw_object_pkey", "raw_object", "p")
  , ("raw_object_eid_uq", "raw_object", "u")
  , ("raw_object_bucket_key_uq", "raw_object", "u")
  , ("raw_object_account_fk_fkey", "raw_object", "f")
  , ("raw_object_capture_kind_chk", "raw_object", "c")
  , ("raw_object_sha256_len_chk", "raw_object", "c")
  , ("raw_object_byte_size_chk", "raw_object", "c")
  , ("conversation_pkey", "conversation", "p")
  , ("conversation_eid_uq", "conversation", "u")
  , ("conversation_account_thread_uq", "conversation", "u")
  , ("conversation_account_fk_fkey", "conversation", "f")
  , ("conversation_latest_raw_fk_fkey", "conversation", "f")
  , ("conversation_vendor_chk", "conversation", "c")
  , ("conversation_thread_id_nonempty_chk", "conversation", "c")
  , ("conversation_sha256_len_chk", "conversation", "c")
  , ("conversation_msg_count_chk", "conversation", "c")
  , ("conversation_previous_pkey", "conversation_previous", "p")
  , ("conversation_previous_conv_fk_fkey", "conversation_previous", "f")
  , ("conversation_previous_raw_fk_fkey", "conversation_previous", "f")
  , ("conversation_previous_sha256_len_chk", "conversation_previous", "c")
  , ("conversation_previous_msg_count_chk", "conversation_previous", "c")
  , ("message_pkey", "message", "p")
  , ("message_eid_uq", "message", "u")
  , ("message_conversation_seq_uq", "message", "u")
  , ("message_conversation_fk_fkey", "message", "f")
  , ("message_raw_object_fk_fkey", "message", "f")
  , ("message_seq_no_chk", "message", "c")
  , ("message_role_chk", "message", "c")
  , ("message_sha256_len_chk", "message", "c")
  , ("message_block_pkey", "message_block", "p")
  , ("message_block_eid_uq", "message_block", "u")
  , ("message_block_msg_seq_uq", "message_block", "u")
  , ("message_block_message_fk_fkey", "message_block", "f")
  , ("message_block_seq_chk", "message_block", "c")
  , ("message_block_kind_chk", "message_block", "c")
  , ("message_block_sha256_len_chk", "message_block", "c")
  , ("message_previous_pkey", "message_previous", "p")
  , ("message_previous_conv_fk_fkey", "message_previous", "f")
  , ("message_previous_raw_fk_fkey", "message_previous", "f")
  , ("message_previous_seq_chk", "message_previous", "c")
  , ("message_previous_role_chk", "message_previous", "c")
  , ("message_previous_reason_chk", "message_previous", "c")
  , ("message_previous_sha256_len_chk", "message_previous", "c")
  , ("sync_run_pkey", "sync_run", "p")
  , ("sync_run_account_fk_fkey", "sync_run", "f")
  , ("sync_run_outcome_chk", "sync_run", "c")
  , ("sync_run_counts_chk", "sync_run", "c")
  ]

-- | Expected explicit secondary indexes: (indexName, tableName, isUnique)
expectedIndexes :: [(Text, Text, Bool)]
expectedIndexes =
  [ ("account_schedule_idx", "account", False)
  , ("raw_object_account_thread_sha_idx", "raw_object", False)
  , ("raw_object_sha256_idx", "raw_object", False)
  , ("conversation_vendor_updated_idx", "conversation", False)
  , ("conversation_latest_raw_idx", "conversation", False)
  , ("conversation_previous_conv_idx", "conversation_previous", False)
  , ("message_conversation_vendor_msg_idx", "message", False)
  , ("message_role_idx", "message", False)
  , ("message_block_kind_idx", "message_block", False)
  , ("message_previous_conv_seq_idx", "message_previous", False)
  , ("sync_run_account_started_idx", "sync_run", False)
  ]

-- | Validate an installed PostgreSQL catalog snapshot against COL-WD02-B's
-- expected tables, views, columns, nullability, constraints, indexes, and revision.
verifyCatalogSnapshot :: CatalogSnapshot -> [Text]
verifyCatalogSnapshot snap =
  if not snap.snapSchemaExists
    then ["Missing PostgreSQL schema: " <> expectedSchemaName]
    else
      tableIssues
        <> viewIssues
        <> columnIssues
        <> constraintIssues
        <> indexIssues
        <> revisionIssues
  where
    tableIssues =
      [ "Missing table: chat." <> ts.tsName
      | ts <- expectedTables
      , Set.notMember ts.tsName snap.snapTables
      ]

    viewIssues =
      [ "Missing view: chat." <> vw
      | vw <- expectedViews
      , Set.notMember vw snap.snapViews
      ]

    columnIssues =
      concatMap checkTableCols expectedTables

    checkTableCols ts
      | Set.notMember ts.tsName snap.snapTables = []
      | otherwise =
          concatMap (checkCol ts.tsName) ts.tsColumns

    checkCol tbl cs =
      case Map.lookup (tbl, cs.csName) snap.snapColumns of
        Nothing ->
          ["Missing column: chat." <> tbl <> "." <> cs.csName]
        Just actualNotNull
          | actualNotNull /= cs.csNotNull ->
              [ "Nullability mismatch on chat."
                  <> tbl
                  <> "."
                  <> cs.csName
                  <> ": expected notNull="
                  <> T.pack (show cs.csNotNull)
                  <> ", actual notNull="
                  <> T.pack (show actualNotNull)
              ]
          | otherwise -> []

    constraintIssues =
      concatMap checkConstraint expectedConstraints

    checkConstraint (cName, expectedTbl, expectedKind) =
      case Map.lookup cName snap.snapConstraints of
        Nothing ->
          ["Missing constraint on chat." <> expectedTbl <> ": " <> cName]
        Just (actualTbl, actualKind)
          | actualTbl /= expectedTbl || actualKind /= expectedKind ->
              [ "Constraint mismatch for "
                  <> cName
                  <> ": expected ("
                  <> expectedTbl
                  <> ", "
                  <> expectedKind
                  <> "), got ("
                  <> actualTbl
                  <> ", "
                  <> actualKind
                  <> ")"
              ]
          | otherwise -> []

    indexIssues =
      concatMap checkIndex expectedIndexes

    checkIndex (idxName, expectedTbl, expectedUq) =
      case Map.lookup idxName snap.snapIndexes of
        Nothing ->
          ["Missing index on chat." <> expectedTbl <> ": " <> idxName]
        Just (actualTbl, actualUq)
          | actualTbl /= expectedTbl || actualUq /= expectedUq ->
              [ "Index mismatch for "
                  <> idxName
                  <> ": expected ("
                  <> expectedTbl
                  <> ", unique="
                  <> T.pack (show expectedUq)
                  <> "), got ("
                  <> actualTbl
                  <> ", unique="
                  <> T.pack (show actualUq)
                  <> ")"
              ]
          | otherwise -> []

    revisionIssues =
      case [r | r <- snap.snapRevisions, r.irCode == expectedRevisionCode] of
        [] ->
          ["Missing schema_revision row for " <> expectedRevisionCode]
        (r : _)
          | r.irVersion /= expectedSchemaVersion ->
              [ "Schema version mismatch for "
                  <> expectedRevisionCode
                  <> ": expected "
                  <> T.pack (show expectedSchemaVersion)
                  <> ", got "
                  <> T.pack (show r.irVersion)
              ]
          | otherwise -> []

-- ----------------------------------------------------------------------------
-- Pure Offline SQL DDL Verifier (guards Support/001_chat_core.sql against drift)
-- ----------------------------------------------------------------------------

verifyDdlScript :: Text -> [Text]
verifyDdlScript rawSql =
  let stripped = stripSqlComments rawSql
      lowerSql = T.toLower stripped
      parsedSnap = parseDdlToSnapshot lowerSql
      structuralIssues = verifyCatalogSnapshot parsedSnap
      tokenIssues = verifyDomainTokensInSql lowerSql
      noAlternationCheckIssues =
        [ "Forbidden turn-alternation trigger/constraint found in SQL DDL"
        | "lag(role)" `T.isInfixOf` lowerSql
        ]
   in structuralIssues <> tokenIssues <> noAlternationCheckIssues

verifyDomainTokensInSql :: Text -> [Text]
verifyDomainTokensInSql lowerSql =
  let vendorTokens =
        map vendorSlug [GoogleAiMode, OpenAiChatGpt, AnthropicClaude, GoogleGemini, ProbeVendor]
      authTokens = map accountAuthStateToText allAccountAuthStates
      captureTokens = map rawCaptureKindToText allRawCaptureKinds
      roleTokens = map messageRoleToText allMessageRoles
      blockTokens = map blockKindToText allBlockKinds
      reasonTokens = map archiveReasonToText allArchiveReasons
      outcomeTokens = map syncRunOutcomeToText allSyncRunOutcomes
      allRequiredLiterals =
        [ ("vendor", v) | v <- vendorTokens ]
          <> [ ("auth_status", a) | a <- authTokens ]
          <> [ ("capture_kind", c) | c <- captureTokens ]
          <> [ ("message.role", r) | r <- roleTokens ]
          <> [ ("message_block.block_kind", b) | b <- blockTokens ]
          <> [ ("message_previous.archive_reason", ar) | ar <- reasonTokens ]
          <> [ ("sync_run.outcome", o) | o <- outcomeTokens ]
   in [ "Missing SQL domain literal for " <> domain <> ": '" <> lit <> "'"
      | (domain, lit) <- allRequiredLiterals
      , not (("'" <> T.toLower lit <> "'") `T.isInfixOf` lowerSql)
      ]

stripSqlComments :: Text -> Text
stripSqlComments =
  T.unlines . map stripLineComment . T.lines
  where
    stripLineComment ln = fst (T.breakOn "--" ln)

parseDdlToSnapshot :: Text -> CatalogSnapshot
parseDdlToSnapshot lowerSql =
  let statements = map T.strip (T.splitOn ";" lowerSql)
      hasSchema = any ("create schema if not exists chat" `T.isInfixOf`) statements
      (tbls, cols, cons) = foldl' collectTable (Set.empty, Map.empty, Map.empty) statements
      vws = foldl' collectView Set.empty statements
      idxs = foldl' collectIndex Map.empty statements
      revs = collectRevisions lowerSql
   in CatalogSnapshot
        { snapSchemaExists = hasSchema
        , snapTables = tbls
        , snapViews = vws
        , snapColumns = cols
        , snapConstraints = cons
        , snapIndexes = idxs
        , snapRevisions = revs
        }
  where
    collectTable (tSet, colMap, conMap) stmt =
      case extractCreateTable stmt of
        Nothing -> (tSet, colMap, conMap)
        Just (tblName, body) ->
          let items = map T.strip (splitTopLevelCommas body)
              primaryKeyCols = extractPrimaryKeyCols items
              (colMap', conMap') =
                foldl' (parseTableItem tblName primaryKeyCols) (colMap, conMap) items
           in (Set.insert tblName tSet, colMap', conMap')

    extractCreateTable :: Text -> Maybe (Text, Text)
    extractCreateTable stmt = do
      let collapsed = collapseWs stmt
      afterPrefix <-
        T.stripPrefix "create table if not exists chat." collapsed
          `orMaybe` T.stripPrefix "create table chat." collapsed
      let tblName = T.takeWhile isIdentChar afterPrefix
          (_, parenPart) = T.breakOn "(" stmt
      inner <- T.stripPrefix "(" parenPart >>= stripTrailingCloseParen
      if T.null tblName then Nothing else Just (tblName, inner)

    stripTrailingCloseParen :: Text -> Maybe Text
    stripTrailingCloseParen txt =
      let trimmed = T.dropWhileEnd isSpace txt
       in T.stripSuffix ")" trimmed

    extractPrimaryKeyCols :: [Text] -> Set Text
    extractPrimaryKeyCols items =
      Set.fromList $
        concatMap
          ( \item ->
              let c = collapseWs item
               in if "constraint " `T.isPrefixOf` c && " primary key (" `T.isInfixOf` c
                    then
                      let (_, afterPk) = T.breakOn "primary key (" c
                          inside = T.takeWhile (/= ')') (T.drop (T.length ("primary key (" :: Text)) afterPk)
                       in map T.strip (T.splitOn "," inside)
                    else []
          )
          items

    parseTableItem ::
      Text ->
      Set Text ->
      (Map (Text, Text) Bool, Map Text (Text, Text)) ->
      Text ->
      (Map (Text, Text) Bool, Map Text (Text, Text))
    parseTableItem tblName pkCols (colMap, conMap) rawItem
      | T.null rawItem = (colMap, conMap)
      | "constraint " `T.isPrefixOf` collapsed =
          let afterKw = T.drop (T.length ("constraint " :: Text)) collapsed
              conName = T.takeWhile isIdentChar afterKw
              rest = T.stripStart (T.drop (T.length conName) afterKw)
              conKind
                | "primary key" `T.isPrefixOf` rest = "p"
                | "unique" `T.isPrefixOf` rest = "u"
                | "foreign key" `T.isPrefixOf` rest = "f"
                | "check" `T.isPrefixOf` rest = "c"
                | otherwise = "?"
           in (colMap, Map.insert conName (tblName, conKind) conMap)
      | otherwise =
          let colName = T.takeWhile isIdentChar collapsed
              isNotNull =
                " not null" `T.isInfixOf` collapsed
                  || "generated always as identity" `T.isInfixOf` collapsed
                  || " primary key" `T.isInfixOf` collapsed
                  || Set.member colName pkCols
           in if T.null colName
                then (colMap, conMap)
                else (Map.insert (tblName, colName) isNotNull colMap, conMap)
      where
        collapsed = collapseWs rawItem

    collectView :: Set Text -> Text -> Set Text
    collectView vSet stmt =
      let c = collapseWs stmt
       in case T.stripPrefix "create or replace view chat." c
            `orMaybe` T.stripPrefix "create view chat." c of
            Nothing -> vSet
            Just rest ->
              let vw = T.takeWhile isIdentChar rest
               in if T.null vw then vSet else Set.insert vw vSet

    collectIndex :: Map Text (Text, Bool) -> Text -> Map Text (Text, Bool)
    collectIndex ixMap stmt =
      let c = collapseWs stmt
          parsed =
            case T.stripPrefix "create unique index if not exists " c
              `orMaybe` T.stripPrefix "create unique index " c of
              Just r -> Just (True, r)
              Nothing ->
                case T.stripPrefix "create index if not exists " c
                  `orMaybe` T.stripPrefix "create index " c of
                  Just r -> Just (False, r)
                  Nothing -> Nothing
       in case parsed of
            Nothing -> ixMap
            Just (isUq, afterPrefix) ->
              let idxName = T.takeWhile isIdentChar afterPrefix
                  (_, afterOn) = T.breakOn " on chat." afterPrefix
                  tblRest = T.drop (T.length (" on chat." :: Text)) afterOn
                  tblName = T.takeWhile isIdentChar tblRest
               in if T.null idxName || T.null tblName
                    then ixMap
                    else Map.insert idxName (tblName, isUq) ixMap

    collectRevisions :: Text -> [InstalledRevision]
    collectRevisions sqlTxt =
      let c = collapseWs sqlTxt
       in if "insert into chat.schema_revision" `T.isInfixOf` c
            && ("'" <> T.toLower expectedRevisionCode <> "'") `T.isInfixOf` c
            && (", " <> T.pack (show expectedSchemaVersion) <> ",") `T.isInfixOf` c
            then
              [ InstalledRevision
                  { irCode = expectedRevisionCode
                  , irVersion = expectedSchemaVersion
                  , irAppliedAt = read "2026-12-26 00:00:00 UTC"
                  , irDescription = "DDL static seed"
                  }
              ]
            else []

    isIdentChar :: Char -> Bool
    isIdentChar ch = isAlphaNum ch || ch == '_'

    collapseWs :: Text -> Text
    collapseWs = T.unwords . T.words

    orMaybe :: Maybe a -> Maybe a -> Maybe a
    orMaybe (Just x) _ = Just x
    orMaybe Nothing y = y

-- | Split a SQL table body on top-level commas (ignoring commas inside
-- parentheses or single-quoted SQL string literals).
splitTopLevelCommas :: Text -> [Text]
splitTopLevelCommas = reverse . flush . T.foldl' step (0 :: Int, False, [], [])
  where
    step (depth, inQuote, curRev, acc) ch
      | ch == '\'' = (depth, not inQuote, ch : curRev, acc)
      | inQuote = (depth, inQuote, ch : curRev, acc)
      | otherwise =
          case ch of
            '(' -> (depth + 1, False, ch : curRev, acc)
            ')' -> (max 0 (depth - 1), False, ch : curRev, acc)
            ',' | depth == 0 -> (0, False, [], T.pack (reverse curRev) : acc)
            _ -> (depth, False, ch : curRev, acc)

    flush (_, _, curRev, acc) =
      let lastSeg = T.pack (reverse curRev)
       in if T.null (T.strip lastSeg) then acc else lastSeg : acc
