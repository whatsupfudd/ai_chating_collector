{-# LANGUAGE QuasiQuotes #-}

module DB.Opers
  ( applyRawDdl
  , inspectChatCatalog
  ) where

import Collector.Infra.Store.SchemaSpec
  ( CatalogSnapshot (..)
  , InstalledRevision (..)
  , expectedSchemaName
  )
import Data.ByteString (ByteString)
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Vector (Vector)
import qualified Data.Vector as V
import Hasql.Session (Session, sql, statement)
import Hasql.Statement (Statement)
import qualified Hasql.TH as TH

-- | Execute a raw multi-statement SQL DDL migration script (such as
-- @Support/001_chat_core.sql@) idempotently on the active PostgreSQL connection.
applyRawDdl :: ByteString -> Session ()
applyRawDdl = sql

-- | Inspect live PostgreSQL @pg_catalog@ metadata for the @chat@ schema so
-- @collector qualify-schema@ and startup readiness checks can verify every
-- table, view, column, nullability flag, constraint, index, and revision row.
inspectChatCatalog :: Session CatalogSnapshot
inspectChatCatalog = do
  mbSchema <- statement expectedSchemaName selectSchemaExistsStmt
  if not (isJust mbSchema)
    then
      pure
        CatalogSnapshot
          { snapSchemaExists = False
          , snapTables = Set.empty
          , snapViews = Set.empty
          , snapColumns = Map.empty
          , snapConstraints = Map.empty
          , snapIndexes = Map.empty
          , snapRevisions = []
          }
    else do
      relVec <- statement expectedSchemaName selectRelationsStmt
      colVec <- statement expectedSchemaName selectColumnsStmt
      conVec <- statement expectedSchemaName selectConstraintsStmt
      idxVec <- statement expectedSchemaName selectIndexesStmt
      let relList = V.toList relVec
          tblSet = Set.fromList [name | (name, kind) <- relList, kind == "r"]
          vwSet = Set.fromList [name | (name, kind) <- relList, kind == "v"]
          colMap =
            Map.fromList
              [ ((tbl, col), notNull)
              | (tbl, col, notNull) <- V.toList colVec
              ]
          conMap =
            Map.fromList
              [ (conName, (tbl, conType))
              | (tbl, conName, conType) <- V.toList conVec
              ]
          idxMap =
            Map.fromList
              [ (idxName, (tbl, isUq))
              | (tbl, idxName, isUq) <- V.toList idxVec
              ]
      revs <-
        if Set.member "schema_revision" tblSet
          then do
            revVec <- statement () selectSchemaRevisionsStmt
            pure
              [ InstalledRevision
                  { irCode = code
                  , irVersion = ver
                  , irAppliedAt = ts
                  , irDescription = desc
                  }
              | (code, ver, ts, desc) <- V.toList revVec
              ]
          else pure []
      pure
        CatalogSnapshot
          { snapSchemaExists = True
          , snapTables = tblSet
          , snapViews = vwSet
          , snapColumns = colMap
          , snapConstraints = conMap
          , snapIndexes = idxMap
          , snapRevisions = revs
          }

selectSchemaExistsStmt :: Statement Text (Maybe Text)
selectSchemaExistsStmt =
  [TH.maybeStatement|
    select
      n.nspname :: text
    from pg_namespace n
    where n.nspname = $1 :: text
  |]

selectRelationsStmt :: Statement Text (Vector (Text, Text))
selectRelationsStmt =
  [TH.vectorStatement|
    select
      c.relname :: text,
      c.relkind :: text
    from pg_class c
      join pg_namespace n on n.oid = c.relnamespace
    where n.nspname = $1 :: text
    order by c.relname
  |]

selectColumnsStmt :: Statement Text (Vector (Text, Text, Bool))
selectColumnsStmt =
  [TH.vectorStatement|
    select
      c.relname :: text,
      a.attname :: text,
      a.attnotnull :: bool
    from pg_attribute a
      join pg_class c on c.oid = a.attrelid
      join pg_namespace n on n.oid = c.relnamespace
    where n.nspname = $1 :: text
      and c.relkind = 'r'
      and a.attnum > 0
      and a.attisdropped = false
    order by c.relname, a.attnum
  |]

selectConstraintsStmt :: Statement Text (Vector (Text, Text, Text))
selectConstraintsStmt =
  [TH.vectorStatement|
    select
      c.relname :: text,
      con.conname :: text,
      con.contype :: text
    from pg_constraint con
      join pg_class c on c.oid = con.conrelid
      join pg_namespace n on n.oid = c.relnamespace
    where n.nspname = $1 :: text
    order by c.relname, con.conname
  |]

selectIndexesStmt :: Statement Text (Vector (Text, Text, Bool))
selectIndexesStmt =
  [TH.vectorStatement|
    select
      tc.relname :: text,
      ic.relname :: text,
      ix.indisunique :: bool
    from pg_index ix
      join pg_class tc on tc.oid = ix.indrelid
      join pg_class ic on ic.oid = ix.indexrelid
      join pg_namespace n on n.oid = tc.relnamespace
    where n.nspname = $1 :: text
    order by tc.relname, ic.relname
  |]

selectSchemaRevisionsStmt :: Statement () (Vector (Text, Int32, UTCTime, Text))
selectSchemaRevisionsStmt =
  [TH.vectorStatement|
    select
      r.revision_code :: text,
      r.schema_version :: int4,
      r.applied_at :: timestamptz,
      r.description :: text
    from chat.schema_revision r
    order by r.schema_version, r.revision_code
  |]

