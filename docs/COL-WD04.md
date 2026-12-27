# COL-WD04 — OpenAI ChatGPT End-to-End Incremental Ingestion (0.1.4.0)

## Objective

Milestone #4 (`COL-WD04`) delivers end-to-end OpenAI ChatGPT (`chatgpt.com`) conversation extraction, S3 raw JSON archival, V1/V2 DAG linearization into Collector's non-alternating message store, and zero-navigation `update_time` watermark skipping.

## Key Modules Delivered

* `Collector.Vendors.OpenAI.ChatGPT.{Types,WireParser,Linearizer,Driver,Sync}`
  * **V1 & V2 Dual Wire Support:** Parses both OpenAI V1 `mapping` DAG payloads and V2 cursor-paginated `messages` + `FollowConv` pages, handling nullable `create_time` fields, visually hidden system nodes, heterogeneous `multimodal_text` parts, `thoughts` / `reasoning_recap`, `code`, `execution_output`, `tether_quote` / `tether_browsing_display`, `system_error`, and unrecognized future content types (`BlockOpaque`).
  * **Zero-Navigation Watermark Skip:** `listKnownThreadWatermarksByAccount` + `selectOpenAiCandidates` compares `/backend-api/conversations` `update_time` against `chat.conversation.remote_updated_at`, skipping untouched threads without opening thread tabs.
  * **Branch-Aware Delta Archival:** Walks backward from `current_node` to root; when a prompt is edited or a reply regenerated, `ConvRepo` preserves the unchanged prefix and archives the superseded tail with `archive_reason = 'branch_switched'`.
* `Collector.Orchestration.AccountSync` — Dispatches `OpenAiChatGpt` accounts through `syncOpenAiAccount`.
* `Commands.QualifyOpenAi`, `FixtureServer.hs`, `test/Wd04.hs` — Offline regression tests (`Wd01`..`Wd04`), offline JSON/export verifier (`qualify-openai --json <file>`), and live 3-pass CDP -> S3 -> PostgreSQL qualification (`qualify-openai`).

## Validation Commands

```bash
# 1. Build and run full offline regression suite (Wd01..Wd04):
stack build
stack test

# 2. Optional offline verification against an OpenAI conversations.json export:
stack exec -- collector qualify-openai --json /path/to/conversations.json

# 3. Run live 3-pass OpenAI qualification (initial V1+V2 ingest, zero-nav watermark skip, branch_switched update):
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-openai --apply-schema
```
