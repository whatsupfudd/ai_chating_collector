# COL-WD02-B — Unified Multi-Vendor Chat SQL Schema Definition (0.1.2.2)

## Objective

Sub-Workstream `COL-WD02-B` defines the vendor-neutral PostgreSQL schema (`Support/001_chat_core.sql`), canonical content-hashing rules (`Collector.Core.Hash`), unified non-alternating domain model (`Collector.Core.Model`), and live PostgreSQL catalog qualification gate (`collector qualify-schema`).

## Schema Design Highlights (`chat.*`)

1. **`chat.account` — Multi-Vendor Account Registry**
   - Tracks registered accounts across `google-aimode`, `openai-chatgpt`, `anthropic-claude`, `google-gemini`, and `probe`.
   - Stores `profile_locator` (supporting local ports like `"9222"` or split `Host_B` endpoints like `"192.168.1.20:9222"`), `entry_url`, `wire_pattern`, `dom_selector`, `poll_interval_sec`, `top_k_recent`, `enabled`, `auth_status`, `account_meta`, and poll telemetry.

2. **`chat.raw_object` — Content-Addressed S3 Raw Capture Ledger**
   - Links immutable S3 payloads (`s3_bucket`, `s3_key`, 32-byte `sha256`, `byte_size`, `capture_kind`) to `account_fk` and optional `vendor_thread_id`, enabling pre-upload SHA-256 deduplication in `COL-WD02-D`.

3. **`chat.conversation` & `chat.conversation_previous` — Unified Conversation Header**
   - Stores vendor-neutral thread identity `(account_fk, vendor_thread_id)`, `title`, `source_url`, `remote_created_at`, `remote_updated_at` (enabling zero-navigation watermark skips for ChatGPT and Claude), `active_leaf_vendor_id`, 32-byte `content_sha256`, and `message_count`, plus prior header revisions in `chat.conversation_previous`.

4. **`chat.message`, `chat.message_block`, & `chat.message_previous` — Non-Alternating Ordered Message Sequence**
   - Messages are ordered by 0-based `seq_no` (`UNIQUE (conversation_fk, seq_no) DEFERRABLE INITIALLY IMMEDIATE`) with **zero assumption of strict user/assistant alternation**—supporting consecutive user prompts, trailing unanswered prompts, system preambles, and multi-step `assistant -> tool -> tool -> assistant` chains.
   - Each message holds ordered typed blocks (`markdown`, `thinking`, `code`, `artifact`, `tool_call`, `tool_result`, `sources`, `media_pointer`, `system_error`, `opaque`) with per-block and per-message 32-byte SHA-256 digests.
   - `chat.message_previous` preserves superseded states (`edited`, `stream_completed`, `branch_switched`, `truncated`, `repaired`).

5. **`chat.sync_run` & `chat.v_conversation_overview`**
   - `chat.sync_run` records per-pass account sync telemetry; `chat.v_conversation_overview` provides a single cross-vendor query surface.

## Validation Commands

```bash
# 1. Offline DDL contract check + full Wd01 / Wd02a / Wd02b regression suite:
stack test
stack exec -- collector qualify-schema --offline

# 2. Apply Support/001_chat_core.sql and verify live PostgreSQL catalog:
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-schema --apply

# 3. Inspect an already-migrated PostgreSQL database without executing DDL:
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-schema
```
