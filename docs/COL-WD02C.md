# COL-WD02-C — PostgreSQL Repositories, Sequence Delta Engine & Account Scheduling (0.1.2.3)

## Objective

Sub-Workstream `COL-WD02-C` implements the compile-time checked `hasql-th` SQL layer, `hasql-transaction` repositories, non-alternating sequence delta planner, `collector account` CLI, DB-driven `daemon` / `sync-once` scheduling, and the live PostgreSQL qualification gate (`collector qualify-db`).

## Key Modules Delivered

1. **`Collector.Infra.Store.DeltaPlan` (Pure Sequence Diffing & Account Scheduling)**
   - `isAccountDue` & `accountToTarget`: Evaluates due accounts (excluding `disabled` and `auth_required` accounts) and resolves `profile_locator` (`9222`, `192.168.1.20:9222`, `[::1]:9222`) into per-target `Host_B` CDP endpoints.
   - `planConversationDelta`: Computes the longest unchanged prefix `0 .. p-1` across arbitrary non-alternating message sequences, keeping `0 .. p-1` untouched in place, archiving replaced tail messages `p .. N_old-1` to `chat.message_previous` (`stream_completed`, `branch_switched`, `truncated`, `edited`), and inserting new tail messages `p .. N_new-1`.

2. **`Collector.Infra.Store.{Statements,AccountRepo,RawRepo,ConvRepo}`**
   - `Statements`: `Hasql.TH` statements with all parameter/result tuples capped at <= 12 columns.
   - `AccountRepo`: Account upsert, selector resolution (`uid`, `UUID`, `vendor:label`, `label`), enable/disable, locator updates, auth reset, poll status updates, and `chat.sync_run` telemetry.
   - `RawRepo`: Content-addressed `(account_fk, vendor_thread_id, sha256)` lookup and idempotent raw S3 ledger registration (ready for `COL-WD02-D`).
   - `ConvRepo`: `RepeatableRead` transactional conversation/message/block upserts (`SELECT ... FOR UPDATE`), full conversation reconstruction, revision queries, and `chat.v_conversation_overview` queries.

3. **CLI & DB-Driven Daemon Execution (`Commands.Account`, `Commands.QualifyDb`, `Collector.Orchestration.AccountSync`)**
   - `collector account add|list|enable|disable|set-locator|reset-auth`
   - `collector daemon --from-db [--account <SEL>]` and `collector sync-once --from-db [--account <SEL>]`
   - `collector qualify-db [--apply-schema]`

## Validation Workflow

```bash
# 1. Build and run offline cumulative regression suite (Wd01 + Wd02a + Wd02b + Wd02c):
stack build
stack test

# 2. Run live PostgreSQL transactional qualification (self-cleaning synthetic account):
stack exec -- collector -c ~/.fudd/collector/config.yaml qualify-db --apply-schema

# 3. Register an account and run a DB-driven sync pass:
stack exec -- collector -c ~/.fudd/collector/config.yaml account add \
  --vendor google-aimode \
  --label dev-aimode \
  --locator 127.0.0.1:9222 \
  --url https://www.google.com/ai
stack exec -- collector -c ~/.fudd/collector/config.yaml account list
stack exec -- collector -c ~/.fudd/collector/config.yaml sync-once --from-db
```
