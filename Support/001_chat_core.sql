-- ============================================================================
-- COL-WD02-B: Unified Multi-Vendor Chat Collector PostgreSQL Schema (v1)
-- ============================================================================
-- Design principles:
--   1. Vendor-neutral unified view across Google Search AI Mode, OpenAI ChatGPT,
--      Anthropic Claude, and Google Gemini.
--   2. Conversations are represented as a dense 0-based ordered sequence of
--      messages (seq_no = 0, 1, 2, ...) with NO assumption that a user prompt
--      is followed by an assistant answer or vice-versa.
--   3. Content-addressed 32-byte SHA-256 digests (BYTEA) on raw S3 objects,
--      conversations, messages, and blocks enable fast incremental diffing.
--   4. Non-destructive revision tables (conversation_previous, message_previous)
--      archive superseded states on streaming completion, edits, or branch switches.
--   5. Built-in scalar types + named CHECK constraints ensure full compile-time
--      compatibility with Hasql / hasql-th typed statements.
-- ============================================================================

CREATE EXTENSION IF NOT EXISTS pgcrypto;

CREATE SCHEMA IF NOT EXISTS chat;

-- ----------------------------------------------------------------------------
-- 1. Schema Revision Ledger
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.schema_revision (
  revision_code TEXT NOT NULL,
  schema_version INT4 NOT NULL,
  applied_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  description TEXT NOT NULL,
  CONSTRAINT schema_revision_pkey PRIMARY KEY (revision_code),
  CONSTRAINT schema_revision_version_chk CHECK (schema_version > 0)
);

-- ----------------------------------------------------------------------------
-- 2. Registered Chat Accounts
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.account (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  eid UUID NOT NULL DEFAULT gen_random_uuid(),
  vendor TEXT NOT NULL,
  label TEXT NOT NULL,
  profile_locator TEXT NOT NULL,
  entry_url TEXT NOT NULL,
  wire_pattern TEXT NULL,
  dom_selector TEXT NOT NULL DEFAULT 'main, #rcnt, body',
  poll_interval_sec INT4 NOT NULL DEFAULT 300,
  top_k_recent INT4 NOT NULL DEFAULT 12,
  enabled BOOLEAN NOT NULL DEFAULT TRUE,
  auth_status TEXT NOT NULL DEFAULT 'unknown',
  account_meta JSONB NOT NULL DEFAULT '{}'::jsonb,
  last_polled_at TIMESTAMPTZ NULL,
  last_succeeded_at TIMESTAMPTZ NULL,
  last_error TEXT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT account_pkey PRIMARY KEY (uid),
  CONSTRAINT account_eid_uq UNIQUE (eid),
  CONSTRAINT account_vendor_label_uq UNIQUE (vendor, label),
  CONSTRAINT account_vendor_chk CHECK (
    vendor IN ('google-aimode', 'openai-chatgpt', 'anthropic-claude', 'google-gemini', 'probe')
  ),
  CONSTRAINT account_auth_status_chk CHECK (
    auth_status IN ('ok', 'auth_required', 'unknown', 'disabled')
  ),
  CONSTRAINT account_poll_interval_chk CHECK (poll_interval_sec > 0),
  CONSTRAINT account_top_k_chk CHECK (top_k_recent > 0)
);

CREATE INDEX IF NOT EXISTS account_schedule_idx
  ON chat.account (enabled, auth_status, last_polled_at);

-- ----------------------------------------------------------------------------
-- 3. S3 Raw Capture Object Ledger
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.raw_object (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  eid UUID NOT NULL DEFAULT gen_random_uuid(),
  account_fk BIGINT NOT NULL,
  vendor_thread_id TEXT NULL,
  capture_kind TEXT NOT NULL,
  content_type TEXT NOT NULL DEFAULT 'application/octet-stream',
  s3_bucket TEXT NOT NULL,
  s3_key TEXT NOT NULL,
  sha256 BYTEA NOT NULL,
  byte_size INT8 NOT NULL,
  captured_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT raw_object_pkey PRIMARY KEY (uid),
  CONSTRAINT raw_object_eid_uq UNIQUE (eid),
  CONSTRAINT raw_object_bucket_key_uq UNIQUE (s3_bucket, s3_key),
  CONSTRAINT raw_object_account_fk_fkey
    FOREIGN KEY (account_fk) REFERENCES chat.account(uid) ON DELETE CASCADE,
  CONSTRAINT raw_object_capture_kind_chk CHECK (
    capture_kind IN (
      'ndjson_bundle',
      'oai_json',
      'claude_json',
      'gemini_dom',
      'dom_snapshot',
      'discovery_list',
      'probe_bundle'
    )
  ),
  CONSTRAINT raw_object_sha256_len_chk CHECK (octet_length(sha256) = 32),
  CONSTRAINT raw_object_byte_size_chk CHECK (byte_size >= 0)
);

CREATE INDEX IF NOT EXISTS raw_object_account_thread_sha_idx
  ON chat.raw_object (account_fk, vendor_thread_id, sha256);

CREATE INDEX IF NOT EXISTS raw_object_sha256_idx
  ON chat.raw_object (sha256);

-- ----------------------------------------------------------------------------
-- 4. Unified Conversation Header
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.conversation (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  eid UUID NOT NULL DEFAULT gen_random_uuid(),
  account_fk BIGINT NOT NULL,
  vendor TEXT NOT NULL,
  vendor_thread_id TEXT NOT NULL,
  source_url TEXT NOT NULL,
  title TEXT NOT NULL DEFAULT '',
  remote_created_at TIMESTAMPTZ NULL,
  remote_updated_at TIMESTAMPTZ NULL,
  active_leaf_vendor_id TEXT NULL,
  content_sha256 BYTEA NOT NULL,
  message_count INT4 NOT NULL DEFAULT 0,
  conversation_meta JSONB NOT NULL DEFAULT '{}'::jsonb,
  latest_raw_fk BIGINT NULL,
  first_ingested_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  last_synced_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT conversation_pkey PRIMARY KEY (uid),
  CONSTRAINT conversation_eid_uq UNIQUE (eid),
  CONSTRAINT conversation_account_thread_uq UNIQUE (account_fk, vendor_thread_id),
  CONSTRAINT conversation_account_fk_fkey
    FOREIGN KEY (account_fk) REFERENCES chat.account(uid) ON DELETE CASCADE,
  CONSTRAINT conversation_latest_raw_fk_fkey
    FOREIGN KEY (latest_raw_fk) REFERENCES chat.raw_object(uid) ON DELETE SET NULL,
  CONSTRAINT conversation_vendor_chk CHECK (
    vendor IN ('google-aimode', 'openai-chatgpt', 'anthropic-claude', 'google-gemini', 'probe')
  ),
  CONSTRAINT conversation_thread_id_nonempty_chk CHECK (btrim(vendor_thread_id) <> ''),
  CONSTRAINT conversation_sha256_len_chk CHECK (octet_length(content_sha256) = 32),
  CONSTRAINT conversation_msg_count_chk CHECK (message_count >= 0)
);

CREATE INDEX IF NOT EXISTS conversation_vendor_updated_idx
  ON chat.conversation (vendor, remote_updated_at, last_synced_at);

CREATE INDEX IF NOT EXISTS conversation_latest_raw_idx
  ON chat.conversation (latest_raw_fk);

-- ----------------------------------------------------------------------------
-- 5. Conversation Header Revision Trail
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.conversation_previous (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  conversation_fk BIGINT NOT NULL,
  prior_title TEXT NOT NULL,
  prior_remote_updated_at TIMESTAMPTZ NULL,
  prior_active_leaf_vendor_id TEXT NULL,
  prior_content_sha256 BYTEA NOT NULL,
  prior_message_count INT4 NOT NULL,
  prior_raw_fk BIGINT NULL,
  superseded_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT conversation_previous_pkey PRIMARY KEY (uid),
  CONSTRAINT conversation_previous_conv_fk_fkey
    FOREIGN KEY (conversation_fk) REFERENCES chat.conversation(uid) ON DELETE CASCADE,
  CONSTRAINT conversation_previous_raw_fk_fkey
    FOREIGN KEY (prior_raw_fk) REFERENCES chat.raw_object(uid) ON DELETE SET NULL,
  CONSTRAINT conversation_previous_sha256_len_chk CHECK (octet_length(prior_content_sha256) = 32),
  CONSTRAINT conversation_previous_msg_count_chk CHECK (prior_message_count >= 0)
);

CREATE INDEX IF NOT EXISTS conversation_previous_conv_idx
  ON chat.conversation_previous (conversation_fk, superseded_at);

-- ----------------------------------------------------------------------------
-- 6. Unified Ordered Message Sequence (No Role-Alternation Assumption)
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.message (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  eid UUID NOT NULL DEFAULT gen_random_uuid(),
  conversation_fk BIGINT NOT NULL,
  seq_no INT4 NOT NULL,
  vendor_msg_id TEXT NULL,
  vendor_parent_id TEXT NULL,
  role TEXT NOT NULL,
  author_name TEXT NULL,
  remote_created_at TIMESTAMPTZ NULL,
  remote_updated_at TIMESTAMPTZ NULL,
  is_complete BOOLEAN NOT NULL DEFAULT TRUE,
  msg_sha256 BYTEA NOT NULL,
  vendor_meta JSONB NOT NULL DEFAULT '{}'::jsonb,
  raw_object_fk BIGINT NULL,
  ingested_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT message_pkey PRIMARY KEY (uid),
  CONSTRAINT message_eid_uq UNIQUE (eid),
  CONSTRAINT message_conversation_seq_uq
    UNIQUE (conversation_fk, seq_no) DEFERRABLE INITIALLY IMMEDIATE,
  CONSTRAINT message_conversation_fk_fkey
    FOREIGN KEY (conversation_fk) REFERENCES chat.conversation(uid) ON DELETE CASCADE,
  CONSTRAINT message_raw_object_fk_fkey
    FOREIGN KEY (raw_object_fk) REFERENCES chat.raw_object(uid) ON DELETE SET NULL,
  CONSTRAINT message_seq_no_chk CHECK (seq_no >= 0),
  CONSTRAINT message_role_chk CHECK (
    role IN ('user', 'assistant', 'system', 'tool', 'unknown')
  ),
  CONSTRAINT message_sha256_len_chk CHECK (octet_length(msg_sha256) = 32)
);

CREATE INDEX IF NOT EXISTS message_conversation_vendor_msg_idx
  ON chat.message (conversation_fk, vendor_msg_id);

CREATE INDEX IF NOT EXISTS message_role_idx
  ON chat.message (role);

-- ----------------------------------------------------------------------------
-- 7. Ordered Typed Content Blocks Within Each Message
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.message_block (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  eid UUID NOT NULL DEFAULT gen_random_uuid(),
  message_fk BIGINT NOT NULL,
  block_seq INT4 NOT NULL,
  block_kind TEXT NOT NULL,
  language TEXT NULL,
  title TEXT NULL,
  body_text TEXT NOT NULL DEFAULT '',
  structured_payload JSONB NOT NULL DEFAULT '{}'::jsonb,
  block_sha256 BYTEA NOT NULL,
  CONSTRAINT message_block_pkey PRIMARY KEY (uid),
  CONSTRAINT message_block_eid_uq UNIQUE (eid),
  CONSTRAINT message_block_msg_seq_uq UNIQUE (message_fk, block_seq),
  CONSTRAINT message_block_message_fk_fkey
    FOREIGN KEY (message_fk) REFERENCES chat.message(uid) ON DELETE CASCADE,
  CONSTRAINT message_block_seq_chk CHECK (block_seq >= 0),
  CONSTRAINT message_block_kind_chk CHECK (
    block_kind IN (
      'markdown',
      'thinking',
      'code',
      'artifact',
      'tool_call',
      'tool_result',
      'sources',
      'media_pointer',
      'system_error',
      'opaque'
    )
  ),
  CONSTRAINT message_block_sha256_len_chk CHECK (octet_length(block_sha256) = 32)
);

CREATE INDEX IF NOT EXISTS message_block_kind_idx
  ON chat.message_block (block_kind);

-- ----------------------------------------------------------------------------
-- 8. Superseded Message Revision Trail
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.message_previous (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  conversation_fk BIGINT NOT NULL,
  prior_message_eid UUID NOT NULL,
  prior_seq_no INT4 NOT NULL,
  vendor_msg_id TEXT NULL,
  vendor_parent_id TEXT NULL,
  role TEXT NOT NULL,
  author_name TEXT NULL,
  remote_created_at TIMESTAMPTZ NULL,
  remote_updated_at TIMESTAMPTZ NULL,
  was_complete BOOLEAN NOT NULL,
  msg_sha256 BYTEA NOT NULL,
  vendor_meta JSONB NOT NULL DEFAULT '{}'::jsonb,
  archived_blocks JSONB NOT NULL DEFAULT '[]'::jsonb,
  raw_object_fk BIGINT NULL,
  archive_reason TEXT NOT NULL,
  superseded_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT message_previous_pkey PRIMARY KEY (uid),
  CONSTRAINT message_previous_conv_fk_fkey
    FOREIGN KEY (conversation_fk) REFERENCES chat.conversation(uid) ON DELETE CASCADE,
  CONSTRAINT message_previous_raw_fk_fkey
    FOREIGN KEY (raw_object_fk) REFERENCES chat.raw_object(uid) ON DELETE SET NULL,
  CONSTRAINT message_previous_seq_chk CHECK (prior_seq_no >= 0),
  CONSTRAINT message_previous_role_chk CHECK (
    role IN ('user', 'assistant', 'system', 'tool', 'unknown')
  ),
  CONSTRAINT message_previous_reason_chk CHECK (
    archive_reason IN ('edited', 'stream_completed', 'branch_switched', 'truncated', 'repaired')
  ),
  CONSTRAINT message_previous_sha256_len_chk CHECK (octet_length(msg_sha256) = 32)
);

CREATE INDEX IF NOT EXISTS message_previous_conv_seq_idx
  ON chat.message_previous (conversation_fk, prior_seq_no, superseded_at);

-- ----------------------------------------------------------------------------
-- 9. Per-Account Sync Execution Ledger
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS chat.sync_run (
  uid BIGINT GENERATED ALWAYS AS IDENTITY,
  account_fk BIGINT NOT NULL,
  started_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  finished_at TIMESTAMPTZ NULL,
  outcome TEXT NOT NULL,
  threads_discovered INT4 NOT NULL DEFAULT 0,
  threads_skipped INT4 NOT NULL DEFAULT 0,
  threads_inserted INT4 NOT NULL DEFAULT 0,
  threads_updated INT4 NOT NULL DEFAULT 0,
  error_detail TEXT NULL,
  CONSTRAINT sync_run_pkey PRIMARY KEY (uid),
  CONSTRAINT sync_run_account_fk_fkey
    FOREIGN KEY (account_fk) REFERENCES chat.account(uid) ON DELETE CASCADE,
  CONSTRAINT sync_run_outcome_chk CHECK (
    outcome IN ('running', 'ok', 'auth_required', 'cdp_error', 'storage_error', 'driver_error')
  ),
  CONSTRAINT sync_run_counts_chk CHECK (
    threads_discovered >= 0
      AND threads_skipped >= 0
      AND threads_inserted >= 0
      AND threads_updated >= 0
  )
);

CREATE INDEX IF NOT EXISTS sync_run_account_started_idx
  ON chat.sync_run (account_fk, started_at);

-- ----------------------------------------------------------------------------
-- 10. Unified Cross-Vendor Conversation Overview View
-- ----------------------------------------------------------------------------
CREATE OR REPLACE VIEW chat.v_conversation_overview AS
SELECT
  c.uid AS conversation_uid,
  c.eid AS conversation_eid,
  a.uid AS account_uid,
  a.eid AS account_eid,
  a.label AS account_label,
  c.vendor AS vendor,
  c.vendor_thread_id AS vendor_thread_id,
  c.title AS title,
  c.source_url AS source_url,
  c.message_count AS message_count,
  encode(c.content_sha256, 'hex') AS content_sha256_hex,
  c.remote_created_at AS remote_created_at,
  c.remote_updated_at AS remote_updated_at,
  c.first_ingested_at AS first_ingested_at,
  c.last_synced_at AS last_synced_at
FROM chat.conversation c
JOIN chat.account a ON a.uid = c.account_fk;

-- ----------------------------------------------------------------------------
-- 11. Record Installed Schema Revision
-- ----------------------------------------------------------------------------
INSERT INTO chat.schema_revision (revision_code, schema_version, description)
VALUES (
  'COL-WD02-B',
  1,
  'Initial unified multi-vendor chat account registry, S3 raw ledger, and non-alternating message store'
)
ON CONFLICT (revision_code) DO NOTHING;
