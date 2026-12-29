# AGENTS.md

Guidance for coding agents working in this repository.

## Project overview

An OCaml **research simulator** for a single-venue HFT market-making strategy, plus risk controls, backtest metrics, Monte Carlo/latency analysis, and a capital planner. It is written in a Jane Street-ish style using `Core`, `Async`, `ppx_jane`, `Command`, sexp deriving, and inline tests.

**Not a live trading system.** There is no exchange/broker connectivity, real market data, or order routing. Do not add real trading connectivity, credentials, or network calls without an explicit user request and appropriate safety review. Synthetic backtest results must never be presented as evidence of real profitability.

## Toolchain

The OCaml toolchain is installed **inside the repository** under `.toolchain/` (gitignored, ~1.5 GB); it is not on `PATH` by default. Local machine-specific environment variables live in a gitignored top-level `.env` generated during setup; do not use or modify `.envrc`.

```bash
./scripts/bootstrap.sh   # installs missing toolchain + dev deps into .toolchain/ and writes .env; idempotent
source scripts/env.sh    # loads .env; puts opam + switch hft on PATH
```

- opam: `.toolchain/bin/opam` (2.6.1)
- opam root: `.toolchain/opam`, switch `hft`
- cache: `.toolchain/cache` (stored in `.env` as `XDG_CACHE_HOME`)
- local env file: `.env` (gitignored), containing `OPAMROOT`, `OPAMROOTISOK`, `XDG_CACHE_HOME`, `HFT_TOOLCHAIN_BIN`, `HFT_SWITCH_BIN` with absolute paths
- OCaml 5.2.1; Core v0.17.2, Async v0.17.0, ppx_jane v0.17.0, Dune 3.25.0
- `scripts/bootstrap.sh` downloads opam if missing, initializes `.toolchain/opam`, creates switch `hft` if missing, installs/ensures `dune core async ppx_jane`, and writes/refreshes `.env` (run it again after moving the repo).
- `scripts/env.sh` loads `.env` (errors with instructions if missing) and idempotently prepends the toolchain binary dirs to `PATH`.
- Do not commit `.env`, `.toolchain/`, or `_build/`; all are gitignored.

If `dune` or `ocaml` is missing, run `./scripts/bootstrap.sh`, then `source scripts/env.sh`, before troubleshooting anything else. If `.env` is missing, re-run `./scripts/bootstrap.sh` to regenerate it. Do not move the toolchain outside the repository or install system packages.

## Common commands

```bash
./scripts/bootstrap.sh          # only needed if .toolchain/ is missing/incomplete
source scripts/env.sh

dune build                      # build library + CLI
dune build @all                 # full build including inline test targets
dune runtest --force            # run all inline tests
dune exec hft -- -help          # CLI help

# CLI subcommands (Core.Command uses single-dash flags, e.g. -seed 42)
dune exec hft -- backtest
dune exec hft -- backtest -seed 7 -duration 10
dune exec hft -- monte-carlo -runs 20
dune exec hft -- latency-sweep -runs 10 -latencies-ms 0.5,1,2,5,10,20
dune exec hft -- capital
dune exec hft -- paper -duration 10 -speed 10
```

Do not edit anything under `_build/`. Run tests after changes, especially for order book, strategy, risk, engine, or capital logic.

## Repository map

| Path | Responsibility |
|---|---|
| `lib/rng.ml` | Deterministic SplitMix64 PRNG; avoids stdlib Random version differences. |
| `lib/types.ml` | Domain types: `Side`, `Owner`, `Liquidity`, `Bbo`, `Trade`, `Feed_update`, `Execution`. |
| `lib/config.ml` | `Config.t` for the synthetic market and latency clocks, defaults, validation. |
| `lib/book.ml` | Price-time-priority limit order book with lazy cancel tombstones, matching, post-only rejection, and external-only BBO. |
| `lib/risk.ml` | `Risk.Config`, pre-trade checks, rolling message-rate window, one-way loss kill switch. |
| `lib/strategy.ml` | `Strategy.Config`, strategy state machine, quote/risk/exposure logic, callbacks returning `action list`, inline tests. |
| `lib/engine.ml` | Discrete-event simulator: event queue, background market maker, external flow, latency delivery, fills, markouts, samples, `create`/`run_until`/`summary`. |
| `lib/metrics.ml` | `Metrics.t`, return/edge helpers, max drawdown. |
| `lib/backtest.ml` | One-run helper around `Engine`. |
| `lib/analysis.ml` | Multi-seed runs, summary stats, latency sweep. |
| `lib/capital.ml` | Capital formulas, ruin cushion, illustrative scenarios and capital tests. |
| `lib/report.ml` | Terminal table and report formatting. |
| `bin/main.ml` | Core.Command/Async CLI: `backtest`, `monte-carlo`, `latency-sweep`, `capital`, `paper`. |
| `bin/dune` | Executable `main` with public name `hft`; `(modules main)` is required for preprocessing. |
| `README.md` | User-facing documentation, formulas, assumptions, results, sources. |
| `scripts/env.sh` | Loads the gitignored `.env` and activates the project-local toolchain (`OPAMROOT`, `PATH`, local cache). |
| `scripts/bootstrap.sh` | Idempotently installs missing opam/OCaml/switch/dev deps into `.toolchain/` and writes/refreshes `.env`. |
| `.gitignore` | Ignores `.toolchain/`, generated `.env`, and build/editor artifacts. |

Dependency direction is roughly: `rng`/`types`/`config` → `book`/`risk`/`strategy` → `engine` → `backtest`/`analysis`; `capital` is independent; `report` depends on metrics/analysis/capital; `bin/main.ml` wires everything.

## Domain conventions and invariants

### Units and representations

- **Prices are integer ticks**, where 1 tick = 1 US cent (`$100.00` = `10000`). Keep matching/book/strategy math integer-based.
- **Quantities are integer shares.**
- **Time** inside the engine uses `Time_ns.t` / `Time_ns.Span.t`; simulation starts at `Time_ns.epoch`. Never use wall-clock time, `Unix.gettimeofday`, or sleeps in simulator logic.
- Strategy cash is tracked in float **cents** (`Strategy.cash_cents`); dollars appear only in reporting/metrics (`/. 100.0`).
- Fees in `Engine`: `total_fee_cents` is a cash cost — positive = fees paid, negative = net rebate received. `Metrics.gross_pnl_dollars = net_pnl_dollars + fees_paid_dollars`, so gross excludes rebate income.
- Markouts are per share in ticks (cents), measured against the external mid at `fill_time + markout_horizon`.

### No look-ahead and latency

- The strategy only sees `Feed_update` values delivered through `Feed_delivery` events after `feed_latency`.
- Every `Strategy.action` (`Submit` / `Cancel`) is scheduled by `Engine` and reaches the exchange after `order_latency`. Do not execute strategy actions immediately inside `Strategy`.
- `Engine.run_until` must stay resumable and deterministic: processing in arbitrary chunks must equal one continuous run (enforced by an inline test). Event ordering is `(timestamp, sequence number)`.
- The reference feed published to the strategy is `Book.external_bbo` (external liquidity only); matching always uses the full book. Preserve this separation unless intentionally changing the model and its docs.

### Background market maker and queue priority

- Background orders at unchanged prices are **kept** across refreshes; only depleted levels are replenished, behind existing orders.
- A hysteresis band (`background_repricing_band`) prevents re-quoting on half-tick flicker. Reverting to cancel-all/re-add-every-refresh destroys queue priority and breaks the intended economics/results.
- Background limit orders may cross resting strategy quotes; those crossings become strategy fills.

### Strategy/engine callback contract

- `Strategy.on_feed`, `on_fill`, and `on_sample` return `action list`; `on_cancel` and `on_reject` update bookkeeping.
- `Engine` maps client order IDs to exchange order IDs, calls `Strategy.on_reject` on post-only rejection, `Strategy.on_cancel` on confirmed cancel, and `Strategy.on_fill` on maker fills.
- In `Strategy.sync_quotes`, cancels are emitted before new submits, so at the exchange cancels arrive first. Exposure calculations intentionally exclude the currently quoted orders; review `Risk.check_order` tests and exposure tests before changing this.
- `Strategy` is post-only by construction; the book rejects any post-only order that would cross the current full book.
- Loss kill switch is one-way and checked from mark-to-market PnL against the strategy's latest feed view; stale feeds also pull quotes via `on_sample`.

## OCaml / code style

- Follow Jane Street-ish conventions already in the files:
  - `open! Core` at top; `open Types` where needed.
  - Use explicit numeric comparisons (`Int.(a < b)`, `Float.(x >= 0.0)`, `Time_ns.Span.(a > zero)`); bare `<`/`>` can resolve to Core's int comparators and fail on floats.
  - Prefer `Option.map x ~f`, `Option.value_map`, pattern matching, and labeled arguments; Core APIs differ from Stdlib.
  - Use `Float.round_up` / `Float.round_down` / `Float.round`; float negation is `-.` (not `-`).
  - `open! Core` does not provide `Int64.add` etc.; use `Int64.( + )`, `Int64.( * )`, `Int64.( lxor )` as in `lib/rng.ml`.
- Warnings are errors in the dev profile. Unused variables/arguments fail the build; use `_` / `~now:_` for intentionally unused labeled arguments.
- Derive sexp (and compare/equal/hash where useful) with `ppx_jane`; don't add new heavy dependencies without a clear need. Library deps: `core`; CLI deps: `hft`, `core`, `core_unix`, `async`, `ppx_jane`.
- Tests are inline in library modules (`let%test_unit`, `[%test_eq: ...]`). Prefer deterministic tests with short simulated durations (`Time_ns.Span.of_sec 1.0`–`2.0`); avoid long runs or wall-clock assertions.
- Do not use polymorphic equality/compare in production logic where typed comparators exist (`Int.equal`, `Bbo.equal`, etc.).

## CLI conventions

- Flags are defined once in `run_flags_param` in `bin/main.ml`; add shared simulation flags there and map them in `configs_of_flags`.
- Use `flag_optional_with_default_doc` so defaults appear in `-help`. Flag docs should start with the argument type (e.g. `"float ..."`).
- Flags are single-dash (`-seed`, `-runs`). Users may type `--flag` from habit; docs/commands should use single dash.
- `paper` is an `Async.Command.async` command driven with `Deferred.bind` / `Clock.after`. It sleeps with `Time_float.Span` (Async clock), while simulation time uses `Time_ns.Span`. Avoid `let%bind` here: local `Command.Let_syntax` opens conflict with Deferred's `Let_syntax`.
- `bin/dune` uses `(modules main)`; if another executable is ever added to `bin/`, give it its own `(modules ...)` and preprocess stanza.

## Changing configuration or strategy parameters

When adding/renaming a config field, update all relevant places:

1. Type + default in `lib/config.ml` (or `Strategy.Config` / `Risk.Config`).
2. Validation (`Config.validate`, `Strategy.Config.validate`, `Risk.Config.validate` where applicable).
3. CLI flag + mapping in `bin/main.ml` (`run_flags`, `run_flags_param`, `configs_of_flags`), if user-tunable.
4. Inline tests and, if defaults/results change, `README.md` example outputs.
5. Any serialization/sexp expectations.

Do **not** tune synthetic defaults just to make results look better. If defaults change, regenerate README result tables with the documented commands and keep the synthetic-market caveat. Determinism for a fixed seed is a core property: changing RNG draw order, event ordering, or refresh/replenish behavior changes results and may require updating expected numbers in docs.

## Capital module notes

- Key formulas: `r = monthly_turnover_x * (gross_edge_bps - variable_cost_bps) / 10000`; break-even = `fixed_cost_monthly / r`; required trading capital = max(break-even, inventory floor, regulatory floor, ruin cushion); total funding = required trading capital + runway reserve + setup.
- Ruin cushion is a Brownian iid-normal approximation using planned-scale monthly dollar PnL mean/std: `C = sigma^2 * ln(1/p) / (2 * mean)`.
- Scenario constants are illustrative assumptions, not forecasts. Tests assert exact scenario totals and formulas (`lib/capital.ml`); update tests, README table, and capital command output together if changing them.
- Keep README distinctions current: FINRA's old $25k pattern-day-trader minimum was replaced by the intraday margin standard effective June 4, 2026 (per FINRA Regulatory Notice 26-10); do not reintroduce outdated $25k claims. Verify current rules before editing regulatory text.

## Safety and scope guardrails

- Do not add live trading, broker/exchange credentials, API keys, or real order placement.
- Do not silently add a dependency on external data or network services.
- Preserve synthetic-result caveats in CLI reports and README; single-run and Monte Carlo results are not evidence of real profitability.
- Do not commit or print secrets if any are introduced by the user; check `git status` before assuming files are yours.
- Never commit `.env` (generated, gitignored) or put project setup into `.envrc`; keep environment generation in `scripts/bootstrap.sh` and loading in `scripts/env.sh`.
- If blocked by the local environment, report the exact failing command and error rather than installing system packages; the project is designed to work with the gitignored, project-local `.toolchain/` installed by `scripts/bootstrap.sh`.
- When adding a new OCaml dependency, update both `scripts/bootstrap.sh` (the `opam install` package list) and `dune-project` / relevant `dune` files, and mention it in `README.md`/`AGENTS.md` if it affects setup. Keep dependencies minimal.
