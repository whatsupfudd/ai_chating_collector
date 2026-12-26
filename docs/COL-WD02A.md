# COL-WD02-A — Split Host_A / Host_B Collector & Chromium Execution (0.1.2.1)

## Objective

Sub-Workstream `COL-WD02-A` enables `collector` running on **Host_A** to interrogate and qualify a remote Chromium instance running on **Host_B** across direct LAN/VPN routes, DNS hostnames, container bridges, and SSH tunnels.

## Root Cause Fixed & Key Enhancements

1. **Routable Qualification Fixture Server (`Collector.Test.FixtureServer`, `Collector.Infra.Browser.Endpoint`, `Commands.Qualify`)**
   - In `COL-WD01`, `qualify-cdp` bound its embedded Warp server solely to `Host_A`'s loopback (`127.0.0.1:<ephemeral>`) and instructed Chromium on `Host_B` to navigate to `http://127.0.0.1:<port>/chat`, causing Chromium on `Host_B` to fail with `net::ERR_CONNECTION_REFUSED`.
   - `withFixtureServerPlan` now binds explicitly to a configurable interface (`0.0.0.0` automatically whenever `Host_B` is remote) and an ephemeral or deterministic TCP port (`--fixture-port` / `browser.fixturePort`).
   - `planFixtureEndpoint` automatically discovers `Host_A`'s local source IP facing `Host_B` via kernel routing lookup (`detectOutboundLocalIp`), or uses an explicit `--fixture-host` / `browser.fixtureHost`.
   - `qualify-cdp` executes a preflight callback probe against `/healthz` and prints topology-specific remediation steps if firewalls or missing SSH reverse tunnels block `Host_B -> Host_A` traffic.

2. **Remote CDP Transport Hardening (`Collector.Infra.Browser.CdpClient`, `Launcher.hs`)**
   - **DNS-Rebinding Compatibility:** Resolves non-`localhost` DNS hostnames to numeric IPs before `/json/*` HTTP calls so Chromium's `DevToolsHttpHandler` never rejects requests with `HTTP 500: Host header is specified and is not an IP address or localhost`.
   - **`webSocketDebuggerUrl` Rewriting:** Automatically rewrites `ws://127.0.0.1:...` URLs returned by `Host_B` (e.g., behind `socat` or port-forwarding) to `(dialHost, cdpPort)`.
   - **Remote Auto-Launch Guard:** Skips local `chromium` process spawning on `Host_A` when `cdpHost` targets a remote `Host_B`.
   - **Per-Target Endpoint Routing:** `AccountTarget` and `daemon.targets` now accept per-target `cdpHost` + `cdpPort`, preparing multi-host `profile_locator` routing for `COL-WD02-C`.

## Running `qualify-cdp` Across Host_A and Host_B

### Topology 1: Direct LAN / VPN Route Between Host_A and Host_B
On **Host_B** (expose CDP on port 9222, e.g., via `--remote-debugging-address=0.0.0.0` or `socat`):
```bash
chromium --remote-debugging-port=9223 --user-data-dir=/tmp/col-prof &
socat TCP-LISTEN:9222,bind=0.0.0.0,fork,reuseaddr TCP:127.0.0.1:9223 &
```

On **Host_A** (`Host_A`'s outbound IP toward `Host_B` is auto-detected, and `FixtureServer` binds `0.0.0.0`):
```bash
stack exec -- collector qualify-cdp --cdp-host <HOST_B_IP_OR_NAME> --cdp-port 9222

# If Host_A runs a host firewall (ufw/firewalld), pin an allowed port:
stack exec -- collector qualify-cdp --cdp-host <HOST_B_IP> --cdp-port 9222 --fixture-port 18885
```

### Topology 2: SSH Tunnel Between Host_A and Host_B
Pin `--fixture-port 18885` and pair local CDP forwarding (`-L`) with reverse fixture forwarding (`-R`):
```bash
# Establish bidirectional tunnel from Host_A to Host_B:
ssh -N -L 9222:127.0.0.1:9222 -R 18885:127.0.0.1:18885 user@Host_B &

# Run qualification on Host_A:
stack exec -- collector qualify-cdp --cdp-port 9222 --fixture-port 18885
```
