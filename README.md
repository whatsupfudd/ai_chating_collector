# collector

**Development increment: COL-WD06 — Managed long-term Linux background operations (0.1.6.0).**

Continuous AI chat conversation collector built on the FUDD application scaffold.

## Quick Start (Developer Environment)

1. Build and run the offline regression test suite:
   ```bash
   stack build
   stack test
   ```
2. Qualify against a live local Chromium instance (either already listening on `--remote-debugging-port=9222` or spawned with `--auto-launch`):
   ```bash
   stack exec -- collector qualify-cdp --cdp-port 9222 --cycles 3 --interval 1
   ```
3. Run a single interrogation pass or start the periodic daemon using a FUDD YAML config (`examples/config.yaml` or `~/.fudd/collector/config.yaml`):
   ```bash
   stack exec -- collector sync-once --cdp-port 9222 --url https://www.google.com/ai
   stack exec -- collector -c examples/config.yaml daemon
   ```

4. Apply and qualify the unified PostgreSQL `chat` schema (`Support/001_chat_core.sql`):
   ```bash
   stack exec -- collector qualify-schema --offline
   stack exec -- collector -c examples/config.yaml qualify-schema --apply
   ```

5. Qualify transactional PostgreSQL repositories and manage registered chat accounts:
   ```bash
   stack exec -- collector -c examples/config.yaml qualify-db --apply-schema
   stack exec -- collector -c examples/config.yaml account list
   stack exec -- collector -c examples/config.yaml daemon --from-db
   ```

6. Qualify content-addressed S3 (`minio-hs`) + PostgreSQL dual-store persistence:
   ```bash
   stack exec -- collector -c examples/config.yaml qualify-storage --apply-schema
   ```

7. Qualify Google Search AI Mode extraction, S3 archival, and incremental updates:
   ```bash
   stack exec -- collector -c examples/config.yaml qualify-aimode --apply-schema
   ```

8. Qualify OpenAI ChatGPT extraction, watermark skipping, and branch-switch archival:
   ```bash
   stack exec -- collector -c examples/config.yaml qualify-openai --apply-schema
   ```

9. Qualify Anthropic Claude extraction, ISO watermark skipping, and branch-switch archival:
   ```bash
   stack exec -- collector -c examples/config.yaml qualify-claude --apply-schema
   ```

10. Qualify the Status/Control HTTP API & auth circuit-breaker resume flow and deploy Linux `systemd` units:
   ```bash
   stack exec -- collector -c examples/config.yaml qualify-ops --apply-schema
   ```

See [docs/COL-WD01.md](docs/COL-WD01.md) through [docs/COL-WD06.md](docs/COL-WD06.md) and [docs/OPERATIONS.md](docs/OPERATIONS.md) for architecture and Linux operations runbook.
