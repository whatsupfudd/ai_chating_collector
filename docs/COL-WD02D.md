# COL-WD02-D — S3 Raw Vault (`minio-hs`) & Dual-Store Integration (0.1.2.4)

## Objective

Sub-Workstream `COL-WD02-D` completes Milestone #2 by integrating FUDD's local `minio-hs` library (`../LocalPkgs/minio-hs`) into `collector`, pairing content-addressed S3 raw object archival (`S3.S3Ops`, `Collector.Infra.Store.RawVault`) with the PostgreSQL `chat.*` repositories and account-driven daemon loop.

## Key Modules Delivered

1. **FUDD `minio-hs` S3 Operations (`src/S3/Types.hs`, `src/S3/S3Ops.hs`, `stack.yaml`, `package.yaml`)**
   - Wires `minio-hs` via `stack.yaml` `extra-deps` and follows the standard FUDD `S3Ops.hs` conventions (`makeS3Conn`, `ensureBucket`, `putBytesWithContentType`, `putFromText`, `putStream`, `putFile`, `getStream`, `getBytes`, `listFiles`, `deleteFile`, `streamHttpResponseToS3`).

2. **Content-Addressed Dual-Store Vault (`src/Collector/Infra/Store/RawVault.hs`)**
   - `serializeBundleNdjson`: Serializes captured CDP wire frames and hydrated DOM snapshots into deterministic `.ndjson` bytes compatible with `single`'s `CaptureFrame` schema while omitting volatile poll wall-clock timestamps so unchanged polls yield identical SHA-256 digests.
   - `archiveRawCapture`: Computes the 32-byte SHA-256 digest, checks `chat.raw_object` for an existing `(account_fk, vendor_thread_id, sha256)` entry to skip redundant S3 `PUT` calls (`RawDeduplicatedExisting`), or uploads to `raw/<vendor>/<account_eid>/<thread>/<YYYY>/<MM>/<DD>/<sha256>.<ext>` (`RawUploadedNew`) and registers the ledger row.
   - `fetchArchivedRawBytes`: Streams archived payloads back from S3 and verifies exact byte length and 32-byte SHA-256 integrity against `chat.raw_object`.

3. **Daemon Dual-Store Wiring & Live Qualification (`Collector.Orchestration.AccountSync`, `Commands.QualifyStorage`)**
   - When `s3store` is configured in `config.yaml`, `daemon --from-db` and `sync-once --from-db` automatically archive raw captures in S3 and populate `chat.conversation.latest_raw_fk` and `chat.message.raw_object_fk`.
   - `collector qualify-storage`: Self-cleaning live qualification gate verifying MinIO/S3 bucket readiness, raw S3 upload, SHA-256 deduplication, byte-for-byte readback integrity, PostgreSQL `raw_object_fk` linkage, and a 2-pass live Chromium CDP -> S3 -> PostgreSQL round-trip.

## Validation Workflow

```bash
# 1. Build with minio-hs and run cumulative offline regression tests (Wd01..Wd02d):
stack build
stack test

# 2. Qualify S3 + PostgreSQL dual-store (add --skip-cdp if testing without Chromium,
#    or pass --cdp-host <HOST_B> / --fixture-port <PORT> in split Host_A/Host_B mode):
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-storage --apply-schema
```