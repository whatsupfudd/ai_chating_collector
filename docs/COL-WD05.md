# COL-WD05 — Anthropic Claude End-to-End Incremental Ingestion (0.1.5.0)

## Objective

Milestone #5 (`COL-WD05`) delivers end-to-end Anthropic Claude (`claude.ai`) organization and conversation discovery, S3 raw JSON archival (`CaptureClaudeJson`), branched `chat_messages` tree linearization into Collector's unified store, and zero-navigation ISO-8601 `updated_at` watermark skipping.

## Key Modules Delivered

* `Collector.Vendors.Anthropic.Claude.{Types,WireParser,Linearizer,Driver,Sync}`
  * **Organization & Conversation Discovery:** Intercepts `/api/organizations` and `/api/organizations/<org>/chat_conversations` with Cloudflare Turnstile and `/login` auth-wall detection (`SyncAuthRequired`).
  * **Rich Content & Artifact Linearization:** Walks backward from `current_leaf_message_uuid` via `parent_message_uuid`, normalizes Claude's sentinel root UUID (`00000000-0000-4000-8000-000000000000`) to `Nothing`, decodes `thinking`, `tool_use` (promoting `name == "artifacts"` to `BlockArtifact`), `tool_result`, `text` (including inline `<antArtifact>` XML tags), and file attachments (`BlockMediaPointer`).
  * **Zero-Navigation ISO Watermark Skip & Branch Archival:** Skips untouched threads whenever `updated_at <= chat.conversation.remote_updated_at`, and archives superseded retry/edit branches with `archive_reason = 'branch_switched'`.
* `Collector.Orchestration.AccountSync` — Dispatches `AnthropicClaude` accounts through `syncClaudeAccount`.
* `Commands.QualifyClaude`, `FixtureServer.hs`, `test/Wd05.hs` — Cumulative regression suite (`Wd01`..`Wd05`), offline export verifier (`qualify-claude --json <file>`), and live 3-pass CDP -> S3 -> PostgreSQL qualification (`qualify-claude`).

## Validation Commands

```bash
# 1. Build and run full offline regression suite (Wd01..Wd05):
stack build
stack test

# 2. Optional offline verification against a Claude Privacy Export conversations.json:
stack exec -- collector qualify-claude --json /path/to/conversations.json

# 3. Run live 3-pass Claude qualification (initial ingest, zero-nav ISO skip, branch_switched archival):
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-claude --apply-schema
```
