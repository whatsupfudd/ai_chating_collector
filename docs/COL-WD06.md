# COL-WD06 — Managed Long-Term Linux Background Operations (0.1.6.0)

## Objective

Milestone #6 (`COL-WD06`) hardens `collector` for unattended 24/7 operation on Linux with transient retry backoff, auth-wall alert hooks, Linux process/lock hygiene utilities, a local Servant Status & Control HTTP API (`/health`, `/accounts/status`, `POST /accounts/:selector/resume`), and `systemd` unit templates for Xpra + Chromium + Collector.

## Validation Commands

```bash
# 1. Build and run full cumulative regression suite (Wd01..Wd06):
stack build
stack test

# 2. Run live Status API & auth circuit-breaker qualification against PostgreSQL:
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-ops --apply-schema
```
