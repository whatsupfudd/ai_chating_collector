# FUDD Collector — Linux Background Operations Runbook (`COL-WD06`)

## 1. Service Topology

Production Linux deployment runs three `systemd` user services (templates under `Support/systemd/`):

1. **`collector-xpra.service`** — Maintains a persistent rootless X11 display (`DISPLAY=:10`) with Xpra HTML5 bound to `127.0.0.1:14500`. Survives SSH/client disconnects so headed Chromium stays online 24/7.
2. **`collector-chromium@<port>.service`** — Runs headed Chromium on `DISPLAY=:10` with an isolated `--user-data-dir` per debugging port (e.g., `9222` for personal accounts, `9223` for organizational accounts) and clears stale `SingletonLock` files automatically before startup.
3. **`collector-daemon.service`** — Runs `collector -c ~/.fudd/collector/config.yaml daemon --from-db --serve-status`, polling due accounts from `chat.account` with transient retry backoff, per-account `auth_required` circuit breakers, alert hooks, and the local Servant Status/Control API on `127.0.0.1:8885`.

## 2. Installing the `systemd` User Units

```bash
mkdir -p ~/.config/systemd/user ~/.fudd/collector/profiles
cp Support/systemd/collector-xpra.service ~/.config/systemd/user/
cp Support/systemd/collector-chromium@.service ~/.config/systemd/user/
cp Support/systemd/collector-daemon.service ~/.config/systemd/user/

systemctl --user daemon-reload
systemctl --user enable --now collector-xpra.service
systemctl --user enable --now collector-chromium@9222.service
systemctl --user enable --now collector-daemon.service

# Allow user services to persist across logouts:
loginctl enable-linger "$USER"
```

## 3. Monitoring & Re-Authentication Workflow

### Inspecting Live Health & Account Status
```bash
curl -s http://127.0.0.1:8885/health | jq .
curl -s http://127.0.0.1:8885/accounts/status | jq .
journalctl --user -u collector-daemon.service -f
```

### Clearing an `auth_required` / Cloudflare Challenge
When an account hits a login redirect or Cloudflare Turnstile wall, `collector` marks `chat.account.auth_status = 'auth_required'`, invokes `ops.alertCmd` (if configured), and pauses polling **only for that account** while all other accounts continue syncing.

1. Forward Xpra HTML5 over SSH from your workstation (or phone) to `Host_B`:
   ```bash
   ssh -N -L 14500:127.0.0.1:14500 user@Host_B
   ```
2. Open `http://127.0.0.1:14500` in a browser, log in or clear the Cloudflare challenge in the live Chromium window, and close the browser tab (Xpra keeps Chromium running).
3. Resume the account via HTTP or CLI without restarting the daemon:
   ```bash
   curl -X POST http://127.0.0.1:8885/accounts/<ACCOUNT_EID>/resume
   # Or via CLI:
   collector -c ~/.fudd/collector/config.yaml account reset-auth <ACCOUNT_EID>
   ```
