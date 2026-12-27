# Changelog for `collector`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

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
