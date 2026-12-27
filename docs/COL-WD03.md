# COL-WD03 — Google Search AI Mode End-to-End Ingestion (0.1.3.0)

## Objective

Milestone #3 (`COL-WD03`) recovers and modularizes the HTML/wire decoding logic from `single/src/Logic/Ingest.hs` and delivers end-to-end Google Search AI Mode ingestion into Collector's dual S3 + PostgreSQL store:
1. **3A — Chromium CDP Extraction:** History sidebar scrolling (`discoverAiModeSidebar`), Google login-wall detection (`SyncAuthRequired`), pre-navigation wire tapping (`/async/folif`, `/async/folwr`, `udm=50`), collapsed turn expansion, and hydrated `#rcnt`/`main` DOM capture (`captureAiModeThread`).
2. **3B — Raw S3 Archival & Unified DB Persistence:** Deterministic `.ndjson` serialization archived via `RawVault.archiveRawCapture`, decoded into non-alternating `CanonicalMessage` sequences with structured `BlockMarkdown` and `BlockSources` blocks, and stored atomically via `ConvRepo.upsertConversation`.
3. **3C — Incremental Extraction & Storage:** Two-tier sidebar selection (`top_k_recent` + unseen threads via `listKnownThreadIdsByAccount`), S3 pre-upload SHA-256 deduplication, and prefix-preserving PostgreSQL delta updates.

## Key Modules Delivered

* `Collector.Infra.Html.{WireDecode,DomAst,Markdown}` — Reusable wire decoding, DOM AST with parameterized `PrunePolicy`, and GFM/LaTeX Markdown rendering recovered from `single`.
* `Collector.Vendors.Google.AiMode.{Types,Decoder,Driver,Sync}` — Full Google Search AI Mode extraction, multi-frame reconciliation, structured citation block extraction, and incremental account sync.
* `Collector.Orchestration.AccountSync` — Dispatches `GoogleAiMode` accounts to the full multi-thread incremental pipeline while recording per-thread `chat.sync_run` counts (`discovered`, `skipped`, `inserted`, `updated`).
* `Commands.QualifyAiMode` & `test/Wd03.hs` — Offline regression suite (`Wd01`..`Wd03`), offline `.ndjson` verification (`qualify-aimode --ndjson <file>`), and live 3-pass CDP -> S3 -> PostgreSQL incremental qualification (`qualify-aimode`).

## Validation Commands

```bash
# 1. Build and run full offline regression suite (Wd01..Wd03):
stack build
stack test

# 2. Verify decoding against an existing .ndjson export from the Chrome extension:
stack exec -- collector qualify-aimode --ndjson /path/to/aimode-capture.ndjson

# 3. Run live 3-pass Google Search AI Mode qualification (initial sync, dedup repeat, incremental append):
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-aimode --apply-schema
```
