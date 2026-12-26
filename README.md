# collector

**Development increment: COL-WD02-B — Unified multi-vendor chat SQL schema definition (0.1.2.2).**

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

See [docs/COL-WD01.md](docs/COL-WD01.md), [docs/COL-WD02A.md](docs/COL-WD02A.md), and [docs/COL-WD02B.md](docs/COL-WD02B.md) for architecture and validation details.
