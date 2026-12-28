# Changelog for `collector`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

## 0.1.6.0 - 2026-12-27
- COL-WD06: Managed long-term Linux background operations (bounded exponential retry backoff, Linux /proc VmRSS watchdog & stale SingletonLock cleanup, rate-limited auth alert hooks, local Servant Status & Control HTTP API on /health /accounts/status /accounts/:sel/resume, systemd unit templates for Xpra + Chromium + collector-daemon, and live qualify-ops gate).

## 0.1.5.0 - 2026-12-27
- COL-WD05: Anthropic Claude end-to-end incremental ingestion (organization & chat_conversations discovery, sentinel root UUID normalization, branched chat_messages tree linearizer, thinking/Artifact/tool/attachment block mapping, S3 CaptureClaudeJson archival, zero-navigation ISO updated_at skip, and live 3-pass qualify-claude gate).

## 0.1.4.0 - 2026-12-27
- COL-WD04: OpenAI ChatGPT end-to-end incremental ingestion (V1 mapping & V2 paginated FollowConv wire parser, active-branch DAG linearizer, heterogeneous multimodal/thoughts/code/tool block mapping, zero-navigation remote update_time watermark skip, branch_switched delta archival, and live 3-pass qualify-openai gate).

## 0.1.3.0 - 2026-12-27
- COL-WD03: Google Search AI Mode end-to-end ingestion (recovered HTML/wire/GFM/LaTeX engine from single/Logic/Ingest.hs, Chromium sidebar discovery & wire+DOM capture, content-addressed S3 raw .ndjson archival, structured BlockSources extraction, top-K + unseen incremental sync, and live 3-pass qualify-aimode gate).

## 0.1.2.4 - 2026-12-27
- COL-WD02-D: FUDD minio-hs S3 raw storage (S3.S3Ops), content-addressed S3 + PostgreSQL RawVault with pre-upload SHA-256 deduplication and readback integrity verification, dual-store daemon sync wiring, and live end-to-end storage qualification (qualify-storage).

## 0.1.2.3 - 2026-12-26
- COL-WD02-C: Typed Hasql/hasql-transaction repositories for chat.account, chat.raw_object, chat.sync_run, and unified non-alternating conversation/message sequences with prefix-preserving incremental delta archival, account management CLI, DB-driven daemon scheduling, and live PostgreSQL transactional qualification (qualify-db).

## 0.1.2.2 - 2026-12-26
- COL-WD02-B: Unified multi-vendor PostgreSQL chat schema (Support/001_chat_core.sql), non-alternating ordered message & block domain model, canonical 32-byte SHA-256 content hashing, static DDL contract verifier, and live PostgreSQL catalog qualification gate (qualify-schema).

## 0.1.2.1 - 2026-12-26
- COL-WD02-A: Split Host_A/Host_B execution for collector and Chromium (routable multi-interface FixtureServer, outbound callback IP discovery, preflight /healthz diagnostics, DNS-rebinding IP resolution, remote webSocketDebuggerUrl rewriting, and --cdp-host / --fixture-* CLI & YAML options).

## 0.1.0.1 - 2026-12-26
- COL-WD01: STM-backed Chromium CDP interrogation engine, bracketed ephemeral tab management, FUDD YAML browser/daemon/S3 configuration, developer polling daemon, and deterministic CDP qualification suite.

## 0.1.0.0 - YYYY-MM-DD
