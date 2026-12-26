# COL-WD01 — Chromium CDP Interrogation Engine & Developer Daemon (0.1.0.1)

## Objective

Milestone #1 (`COL-WD01`) establishes the foundational FUDD daemon loop, YAML configuration schema, and STM-backed Chrome DevTools Protocol (CDP) interrogation engine for `collector`, operated directly within a developer environment.

## Key Capabilities Delivered

1. **FUDD YAML Configuration & `$ENV` Path Resolution (`Options/*`, `S3/Types.hs`, `Collector/Core/Config.hs`)**
   - Fixes `$ENV/subpath` variable expansion in `Options.resolveEnvValue`.
   - Fixes the duplicate `Pc.acquisitionTimeout` pool setting in `DB.Connect.startPg` (`Pc.idlenessTimeout`).
   - Adds `s3store` (aligned with `minio-hs` `S3Config` for `COL-WD02`), `browser`, and `daemon` sections to `config.yaml`.

2. **Deadlock-Free STM CDP Multiplexor & Ephemeral Tab Bracket (`Collector.Infra.Browser.*`)**
   - `CdpClient`: Concurrent WebSocket RPC correlation over `TVar`/`TMVar`, broadcast event `TChan`, per-command timeouts, and immediate fail-fast wakeup of in-flight RPCs on socket disconnect.
   - `TabSession`: `ensureAnchorTab` prevents Chromium from exiting when worker tabs close; `withEphemeralTab` brackets `about:blank` tab creation and `/json/close/<id>` teardown; `withNetworkTap` subscribes to `Network.*` events *before* `Page.navigate` so fast bootstrap API responses are never missed.
   - `Launcher`: Attaches to an existing developer-launched Chromium instance on `127.0.0.1:9222` (or spawns Chromium automatically when `autoLaunch: true` / `--auto-launch` is set).

3. **Continuous Daemon Scheduler & Live Qualification (`Collector.Orchestration.DaemonLoop`, `Commands.Qualify`)**
   - Interruptible STM timer (`SIGINT`/`SIGTERM` exits within milliseconds rather than waiting out a 5-minute sleep), bounded cycle jitter, per-target error isolation, and Cloudflare/login auth-wall detection.
   - `collector qualify-cdp`: Spins up an embedded local Warp SPA chat fixture (`Collector.Test.FixtureServer`), runs multi-cycle live Chromium CDP interrogation, verifies wire JSON capture, DOM hydration, SHA-256 stability, auth-wall detection, and zero tab leaks.

## Developer Workflow

```bash
# 1. Integrate COL-WD01 into the collector checkout
runghc ci/integrate_01.hs /path/to/collector --check
runghc ci/integrate_01.hs /path/to/collector --apply

# 2. Build and run offline deterministic regression suite (mock CDP server)
cd /path/to/collector
stack test

# 3. Launch Chromium in developer mode (or pass --auto-launch to collector)
chromium --remote-debugging-port=9222 --user-data-dir=/tmp/collector-dev-profile &

# 4. Run live Chromium CDP qualification gate
stack exec -- collector qualify-cdp --cdp-port 9222 --cycles 3 --interval 1

# 5. Run ad-hoc single pass or continuous daemon
stack exec -- collector sync-once --cdp-port 9222 --url https://www.google.com/ai
stack exec -- collector -c examples/config.yaml daemon
```
