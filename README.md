# OCaml HFT research workbench

A self-contained, deterministic **high-frequency trading research simulator** in OCaml, written in a Jane Street-ish style (`Core`, `Async`, `ppx_jane`, `Command`, sexp deriving, inline tests).

> **Read this first:** This is a research/education project, **not a live trading system**. It has no exchange connectivity, no real market data, and no order routing. The market is synthetic, so the numbers below are illustrations of mechanics and economics, **not evidence that the strategy is profitable in real markets**. Do not connect it to a brokerage without independent validation, legal/compliance review, and real risk controls.

---

## 1. What is in the repository?

| Module | Purpose |
|---|---|
| `lib/rng.ml` | Deterministic SplitMix64 PRNG; same seed gives the same synthetic market on every machine. |
| `lib/types.ml` | Domain types: sides, BBO, microprice, trades, fills, owners. Prices are integer ticks (1 tick = $0.01). |
| `lib/book.ml` | Price-time-priority limit order book with lazy cancels, post-only rejection, external-only BBO, and matching. |
| `lib/config.ml` | Synthetic-market and latency parameters. |
| `lib/risk.ml` | Pre-trade checks: position limit, open-order limit, price band, stale data, message rate, loss kill switch. |
| `lib/strategy.ml` | Market-making strategy: microprice + order-flow fair value, inventory skew, dynamic spread, toxicity guard, post-only quote management. |
| `lib/engine.ml` | Discrete-event simulator with feed latency, order latency, a background liquidity provider, aggressive flow, markouts and equity sampling. |
| `lib/metrics.ml` | Per-session metrics and drawdown. |
| `lib/backtest.ml` | One-run convenience wrapper. |
| `lib/analysis.ml` | Multi-seed Monte Carlo and latency sweep. |
| `lib/capital.ml` | Break-even, ruin-cushion and all-in capital calculator with illustrative scenarios. |
| `lib/report.ml` | Terminal tables. |
| `bin/main.ml` | CLI: `backtest`, `monte-carlo`, `latency-sweep`, `capital`, `paper`. |

The toolchain is already installed locally under `~/development/`:

- `~/development/bin/opam` — opam 2.6.1
- `~/development/opam` — opam root with switch `hft`
  - OCaml 5.2.1
  - Core v0.17.2, Async v0.17.0, ppx_jane v0.17.0
  - Dune 3.25.0

No system packages were changed; everything lives in `~/development/` and the project directory.

### Quick start

```bash
cd ~/Repos/high-frequency-trading
source scripts/env.sh          # puts the project local opam/OCaml toolchain on PATH

dune build
dune runtest                   # inline tests for book, risk, strategy, engine, capital
dune exec hft -- backtest
dune exec hft -- monte-carlo -runs 20
dune exec hft -- latency-sweep -runs 10
dune exec hft -- capital
dune exec hft -- paper -duration 10 -speed 10
```

`Core.Command` uses single-dash flags (`-seed 42`, not `--seed`). Get help with:

```bash
dune exec hft -- -help
dune exec hft -- backtest -help
dune exec hft -- capital -help
```

### Reproducing the toolchain from scratch

```bash
mkdir -p ~/development/bin ~/development/opam
curl -fsSL https://github.com/ocaml/opam/releases/download/2.6.1/opam-2.6.1-x86_64-linux \
  -o ~/development/bin/opam
chmod +x ~/development/bin/opam

export OPAMROOT="$HOME/development/opam"
~/development/bin/opam init --bare --disable-sandboxing -y --no-setup
~/development/bin/opam switch create hft ocaml-base-compiler.5.2.1 -j 24 -y
~/development/bin/opam install -y -j 24 dune core async ppx_jane
eval "$(~/development/bin/opam env --switch=hft --set-switch)"
```

---

## 2. How much money do you need to make it profitable?

There is **no fixed amount that makes a strategy profitable**. Capital does not create edge; it only determines whether a positive edge can cover fixed costs and survive drawdowns. If your edge after variable costs is zero or negative, scaling capital makes the losses larger, not smaller.

### 2.1 The break-even formula

Let:

- `E_g` = gross PnL per dollar traded, in basis points (bps)
- `E_v` = variable costs (exchange fees, clearing, financing, slippage) per dollar traded, in bps
- `T` = monthly traded notional divided by trading capital (turnover multiple, e.g. `400` means 400× capital traded per month)
- `F` = fixed costs per month (infrastructure, data, people, admin, compliance, …)
- `K` = trading capital

Then monthly return before fixed costs is:

```text
r = T × (E_g − E_v) / 10,000
```

and break-even trading capital is:

```text
K* = F / r = F × 10,000 / (T × (E_g − E_v))
```

A practical capital requirement is:

```text
required trading capital = max(
    K*,                              # covers fixed costs
    peak inventory notional,         # funds the positions
    broker / clearing / regulatory minimum,
    ruin cushion                     # risk-of-ruin buffer
)
total funding = required trading capital + runway reserve + one-time setup
runway reserve = F × runway months
```

The ruin cushion is a sanity check via Brownian motion. If monthly trading PnL (before fixed costs, at the planned scale) has mean `μ` and standard deviation `σ`, the probability of ever drawing down a cushion `C` is approximately `exp(-2 μ C / σ²)`. For a target probability `p`:

```text
C_ruin = σ² × ln(1/p) / (2 μ)
```

This assumes i.i.d. normal PnL and ignores fat tails, autocorrelation, parameter uncertainty and regime changes; use stress tests and scenario analysis on top of it. Fixed costs are funded separately by the runway reserve in this framework.

### 2.2 Illustrative scenarios

Run `dune exec hft -- capital` to regenerate this. These are **planning assumptions, not forecasts**; change the inputs to match your own validated numbers.

| Scenario | Plan trading capital | Break-even trading capital | Required trading capital | Runway + setup | Total to break even | Expected net/month at plan | Plan meets requirement? |
|---|---:|---:|---:|---:|---:|---:|---|
| Home / crypto maker | $50,000 | $83,333 | $83,333 | $12,000 | $95,333 | −$300 | No |
| Lean professional prop (broker-sponsored) | $1,000,000 | $1,000,000 | $1,000,000 | $265,000 | $1,265,000 | $0 | Yes, exactly at break-even |
| Serious colo HFT desk (multi-venue) | $2,500,000 | $2,000,000 | $2,000,000 | $1,590,000 | $3,590,000 | +$20,000 | Yes; all-in at plan $4,090,000 |

Assumptions behind the three rows:

| Input | Home / crypto maker | Lean prop | Colo HFT desk |
|---|---:|---:|---:|
| Gross edge | 1.20 bps | 1.00 bps | 0.90 bps |
| Variable cost | 0.60 bps | 0.50 bps | 0.40 bps |
| Net edge | 0.60 bps | 0.50 bps | 0.50 bps |
| Monthly turnover | 150× | 400× | 800× |
| Return before fixed costs | 0.90%/month | 2.00%/month | 4.00%/month |
| Fixed costs | $750/month | $20,000/month | $80,000/month |
| Peak inventory notional | $25,000 | $250,000 | $750,000 |
| Broker/regulatory floor | $2,000 | $100,000 | $250,000 |
| One-time setup | $3,000 | $25,000 | $150,000 |
| Runway | 12 months | 12 months | 18 months |
| Monthly PnL std-dev | $3,000 | $60,000 | $120,000 |
| Target ruin probability | 1% | 1% | 1% |
| Ruin cushion | $46,052 | $414,465 | $331,572 |

Read the table this way:

- The **home** case does not reach break-even at $50k of trading capital: it needs about $83k of trading capital, or about **$95k all-in** including a 12-month runway and setup, under very optimistic assumptions. It also assumes no salary for yourself; add living costs to fixed costs.
- The **lean professional prop** needs about **$1.265M all-in** just to cover $20k/month of fixed costs at a 0.5 bps net edge and 400× monthly turnover. At exactly $1M trading capital it is at break-even, not compounding a surplus.
- The **serious colo desk** needs about **$3.59M all-in to break even** and about **$4.09M all-in** to run the planned $2.5M trading book, under assumptions that are already favorable (800× monthly turnover at 0.5 bps net).

### 2.3 Realistic planning ranges

Use these as sanity ranges, not quotes:

| Level | Risk capital | Runway / other costs | Notes |
|---|---|---|---|
| Learning / paper trading | $0 | Time + $0–$100/month for data/VPS | No live HFT capability; use simulation and a demo account. |
| Self-funded / home operator | $25k–$100k+ risk capital | 12–18 months of fixed + living costs | Crypto or broker APIs, millisecond+ latency. Edge must come from wider spreads, funding, or slower niches; competing on speed against colocated firms is not realistic. |
| Small professional prop | $0.5M–$2M+ risk capital | 12–18 months opex runway | Broker-sponsored access, proximity hosting, one or two people, real compliance. Our lean scenario is ~$1.27M all-in to break even at $20k/month fixed costs. |
| Serious multi-venue HFT desk | Several million to $25M+ | $50k–$100k+/month fixed costs or much more | Colocation, direct/consolidated feeds, multiple venues, clearing, legal/compliance, several specialists. Our illustrative desk needs ~$4.1M all-in at plan; real costs can exceed that quickly. |
| Jane Street-scale market maker | Not an individual-capital question | Not comparable | Billions in capital, global memberships/clearing, hundreds of engineers and researchers, mature risk/legal/ops. This repository is not a template for that. |

Two important 2026 facts for US readers:

1. **The old $25,000 pattern-day-trader (PDT) minimum is gone.** FINRA Regulatory Notice 26-10 (published April 20, 2026) replaced the PDT framework and its $25,000 minimum equity requirement with an intraday margin standard, effective June 4, 2026 (with a transition period through October 20, 2027 for firms that need it). A **$2,000 minimum equity** remains for margin accounts, firms must monitor intraday margin (the FINRA investor material cites 25% maintenance margin on long margin-eligible equities), and your broker can impose higher requirements. Many websites still quote the old $25k rule. This is general information, not legal advice; check with your broker and counsel.
2. **A retail margin account is not a prop-trading firm.** Proprietary trading firms, broker-dealers and market makers face separate net-capital, market-access, recordkeeping, clearing and supervisory obligations. The capital requirements above are economic planning numbers, not a substitute for those rules.

### 2.4 Operating costs people underestimate

- **Market data and connectivity.** One 2026 crypto-HFT cost breakdown lists a single-venue Nasdaq Depth feed package plus 10 Gbps connectivity and colocation at roughly **$18.6k/month before servers and staff** (`$3,340` depth data + `$1,690` internal distributor + `$100` admin + `$1,000` ITCH port + `$11,000` fibre + `$660` shared cabinet + ~$800 in other fees). Third-party 2026 planning ranges put venue/vendor data access at roughly **$1k–$30k+/month**, colocation and cross-connects at **$1k–$8k/site/month**, and feed handling/normalisation at **$3k–$25k/month** depending on scope. Verify actual tariffs; contracts vary enormously.
- **People.** One loaded specialist can be $150k–$250k+/year; a serious desk needs research, engineering, operations and compliance. For a solo operator, include your own living costs as a fixed cost.
- **Legal, audits, insurance, clearing deposits, memberships and taxes.** These are often six figures before trading begins.
- **Research burn.** You may run for 6–18 months before knowing whether the edge is real; that is what the runway reserve is for.

The formula above is deliberately transparent: plug in your own assumptions:

```bash
dune exec hft -- capital \
  -trading-capital 1000000 \
  -gross-edge-bps 1.0 \
  -variable-cost-bps 0.5 \
  -turnover-x 400 \
  -fixed-cost-monthly 20000 \
  -inventory-notional 250000 \
  -regulatory-minimum 100000 \
  -setup 25000 \
  -runway-months 12 \
  -monthly-pnl-std 60000 \
  -target-ruin-prob 0.01
```

---

## 3. Steps to build a real HFT algorithm

The order below matters. Most failed retail "HFT" projects start at step 8 with a strategy idea and skip 1–7.

1. **Define the legal/business structure and venue.**
   - Are you a retail trader, a proprietary trading firm, or a broker-dealer? Which venue(s), asset class, clearing and market-access arrangements?
   - Data licensing, exchange fees, rebates, order types, risk controls and regulatory obligations differ by venue. Decide this before writing execution code.
   - In this repo: `Capital` models the cost floors; compliance and venue rules are **not** implemented.

2. **Choose a specific edge hypothesis and capacity.**
   - Market making (spread capture + rebates + inventory management), cross-venue arbitrage, latency arbitrage, futures basis, ETF/underlying arb, etc.
   - Write down **who is on the other side and why they trade**, how much edge you expect per trade in bps, expected fill rate, turnover, and why the edge should persist.
   - The strategy here is a single-venue market maker; see `Strategy`.

3. **Acquire and clean real data.**
   - Full-depth order-book updates (L2/L3), trades, auction/official prices, reference data, corporate actions, venue/exchange timestamps.
   - Handle clock synchronization, missing messages, sequence gaps, symbol mapping, halts, and survivorship bias.
   - This repo uses a synthetic generator (`Engine`, `Rng`); it does not include historical data ingestion.

4. **Build an honest event-driven backtester/replay harness.**
   - Model queue position, cancel/replace priority, post-only rejects, latency, fees/rebates, tick size, order types, halts/auctions.
   - Avoid look-ahead: the strategy may only see data that arrived after its latency; orders reach the exchange after latency.
   - Measure more than PnL: markouts at multiple horizons, fills by side/price, inventory distribution, drawdown, reject/ratios, tail events.
   - This repo: `Book`, `Engine`, `Backtest`, `Metrics`, `Analysis`.

5. **Model fair value and alpha.**
   - Start simple: microprice, order-flow imbalance (OFI), queue imbalance, short-horizon returns, cross-asset signals.
   - Estimate out-of-sample; use walk-forward / purged cross-validation; test different volatility and flow regimes.
   - In this repo: `Strategy` computes fair value = external mid + weight × (microprice − mid) + weight × flow EWMA. It is intentionally simple and interpretable.

6. **Design execution and inventory management.**
   - Quote prices and sizes around a reservation price; skew with inventory; widen/pull on toxic flow; respect tick size and post-only.
   - Manage cancel/replace churn and message rates; use client order IDs; reconcile order state after reconnects.
   - In this repo: `Strategy.compute_targets` / `sync_quotes`; order state machine lives in `Strategy` + `Engine`.

7. **Put risk controls around the strategy — not inside its happy path.**
   - Pre-trade limits (position, open orders, price band, order size, stale data, rate limits).
   - Kill switch based on loss, error rate, reject rate, latency, and stale data; cancel-on-disconnect.
   - Hard limits should exist at the gateway/exchange as well as in the strategy. Test failover and recovery.
   - In this repo: `Risk`, called by `Strategy`; `Engine` rejects post-only orders that would cross.

8. **Make the production path fast and deterministic.**
   - Colocate near the matching engine; use kernel bypass, hardware timestamping/PTP, tuned NICs/CPU isolation, lock-free/single-writer designs.
   - Measure latency percentiles (p50/p99/p99.9), not averages; jitter and GC pauses can dominate.
   - Ultra-low-latency production shops often use C++, Rust, or FPGA for hot paths. OCaml (and Jane Street's OxCaml compiler) is excellent for research, control planes and many production services; our code is research-grade and not allocation-tuned for the hot path.
   - In this repo: `Engine` uses an in-process book and event queue. It is a research simulator, not a latency benchmark.

9. **Paper/shadow trade and then pilot small.**
   - Replay live data into the strategy without sending orders; compare simulated fills and markouts with actual market behavior.
   - Start with small size; compare live vs backtest slippage, fill rates and markouts daily. Have a written incident/rollback plan.

10. **Scale capital only after proving edge and operations.**
    - Track live PnL attribution, risk usage, kill-switch drills, reconciliation breaks and venue changes.
    - Use the capital plan: break-even trading capital, inventory floor, regulatory floor, ruin cushion, runway reserve and setup. Keep a buffer above break-even; do not scale during drawdowns without re-validating the edge.

### How Jane Street-ish is this code?

- Uses Jane Street's `Core`, `Async`, `ppx_jane`, `Command`, sexp deriving and inline tests.
- Functional core (`Book`, strategy target logic, capital math) around an imperative event loop.
- Deterministic RNG and event ordering; replay/state-machine separation (`Strategy` returns actions; `Engine` schedules them after latency).
- `Async` powers the wall-clock-paced `paper` command.
- It is **not** Jane Street's production stack; Jane Street's real systems are far larger, use their own compiler/runtime tooling, and are not approximated by a single repository.

---

## 4. Simulator and strategy details

### 4.1 Synthetic market

Every 5 ms (`-refresh-ms`) latent pressure and value evolve:

```text
pressure_t = clip(rho × pressure_{t−1} + sqrt(1 − rho²) × sigma_p × N(0,1), ±clip)
value_t    = value_{t−1} + drift × pressure_t + noise × N(0,1)
```

A background liquidity provider quotes a five-level ladder around `round(value)`:

- Hysteresis band (`background_repricing_band = 0.75` ticks): it only re-quotes when latent value has moved clearly away from its current center. This avoids unrealistic flicker around half-ticks and preserves queue priority.
- At unchanged prices, existing background orders stay in the book; depleted levels are replenished behind existing orders.
- Displayed bid size increases with positive pressure and ask size decreases (and vice versa), giving the strategy a real microprice signal.

Aggressive external market orders arrive as a Poisson process with mean inter-arrival `-trades-per-sec` (default 20/s). Order side probability is `sigmoid(flow_trade_bias × pressure)`; sizes are right-skewed between 100 and 600 shares by default. They match against the full book with price-time priority — including the strategy's resting orders.

Market-data messages and strategy orders cross the latency boundary independently:

- Feed updates (reference BBO + optional trade print) are delivered after `feed_latency` (default 0.2 ms).
- Strategy submits/cancels reach the exchange after `order_latency` (default 0.3 ms).
- Total reaction latency defaults to 0.5 ms.

The reference BBO published to the strategy counts **external** liquidity only (`Book.external_bbo`), so the strategy's own resting quotes do not feed back into its microprice signal. Matching always uses the full book.

### 4.2 Strategy

For external BBO `(bid, bid_size, ask, ask_size)`:

```text
mid       = (bid + ask) / 2
microprice= (bid × ask_size + ask × bid_size) / (bid_size + ask_size)
flow      = time-decayed signed aggressive volume, shrunk by a prior
fair      = mid + microprice_weight × (microprice − mid)
                + flow_weight × flow_edge_ticks × flow
```

- **Order flow EWMA.** Signed volume (`+size` for buy aggressor, `−size` for sell) decays exponentially with time constant `flow_decay_tau` (20 ms) and is divided by `|signed flow| + flow_prior_shares`, keeping the signal roughly in `[-1, 1]`.
- **Reservation price.** `reservation = fair − inventory_skew_ticks_per_100 × (position / 100)`. Long inventory pushes quotes down and reduces bid size; short inventory does the opposite.
- **Spread.** `half_spread = base_half_spread_ticks + volatility_widen_coeff × vol_ema + toxicity_widen_ticks × toxicity`, capped at `max_half_spread_ticks`. Integer spread is `max(1, ceil(2 × half_spread))` ticks; quotes are centered on reservation and clamped so they never cross the external BBO.
- **Toxicity guard.** If `|flow| > toxicity_threshold`, the quote on the side that would be adversely selected shrinks (`1 − toxicity_size_cut × toxicity`); strong buy flow shrinks the ask, strong sell flow shrinks the bid.
- **Sizes and limits.** Bid size shrinks and ask size grows as inventory becomes long (and vice versa), capped by remaining position capacity, risk order-size limits and `min_quote_size`.
- **Quote management.** On each feed/fill the strategy compares desired quotes to live quotes and keeps matching ones. Otherwise it emits cancels first, then new post-only submits. This avoids needless churn and preserves queue priority when nothing changed.

The strategy is a **maker only**: every order is post-only; the exchange simulator rejects any order that would cross the current book. If a fill or a background re-quote arrives before a cancel, the stale strategy quote can be picked off — that is precisely the adverse-selection channel the latency and markout metrics measure.

### 4.3 Risk layer

`Risk.check_order` rejects a new order if any of these fail:

- size ≤ 0 or > `max_order_size`
- price ≤ 0 or more than `max_price_deviation_ticks` from reference mid
- stale feed (`now − last_feed_time > max_stale_feed`)
- worst-case position limit: `position + all open buys ≤ max_position` and `position − all open sells ≥ −max_position`
- total open order shares limit
- message-rate limit over a rolling one-second window

`Risk.check_loss` trips a one-way kill switch when mark-to-market PnL falls below `-max_loss_dollars`; `Strategy` then cancels its live quotes and stops quoting. Missing market data also pulls quotes via `Strategy.on_sample`.

### 4.4 Metrics

- Net PnL is marked to the simulated market's current external mid at session end; inventory is **not** force-liquidated, so liquidation cost is not included.
- `fees_paid_dollars` is net of maker rebates (negative means you received more rebates than fees). `gross_pnl = net + fees_paid` excludes rebate income.
- **Markout**: for each fill, the external mid at `fill_time + 100 ms` minus buy price, or sell price minus that mid, in ticks per share. Positive = favorable; negative = adverse selection. The reported average is share-weighted; `markout_fill_fraction` shows coverage (fills near session end have no markout yet).
- **Max drawdown** is computed on 100 ms equity marks starting from zero PnL.
- Monte Carlo `session_sharpe` is mean/session-PnL divided by its cross-seed standard deviation for one session; it is **not annualized**.

### 4.5 What the simulator does **not** model

- Real exchange protocols, order types, auctions, halts, LULD bands, self-trade prevention, or regulatory reporting.
- Multi-venue routing, latency jitter/distributions, packet loss, clock skew, exchange queue dynamics beyond simple FIFO.
- Market impact from the strategy's own aggressive flow (it only posts), competing HFTs at the same price, or informed traders reacting to the strategy.
- Historical calibration; the parameters are synthetic defaults, not fitted to a real symbol.
- Counterparty/clearing risk, borrow/locate, financing, taxes, corporate actions, or forced liquidation.
- Exchange fee tiers beyond a linear per-share maker rebate / taker fee in the strategy PnL.

---

## 5. Example results (synthetic; default settings)

These come from the checked-in defaults; reproduce with the commands below. They vary with seed and assumptions.

### 5.1 Single backtest

```bash
dune exec hft -- backtest
```

Seed 42 alone is a small **loss**:

```text
Seed 42, duration 60.0 s, reaction latency 0.500 ms (feed 0.200 + order 0.300)
Net PnL            -$4.22
Gross trading PnL  -$32.46
Fees paid         -$28.24   (net rebate received)
Fills              143 / 14,121 shares
Traded notional    $1,408,079
Edge               -0.030 bps
Max drawdown       $48.18
Average 100 ms markout -0.449 ticks/share
```

### 5.2 Monte Carlo across seeds

```bash
dune exec hft -- monte-carlo -runs 20
```

```text
Runs                         20
Mean net PnL / session       +$18.56
Std. dev. net PnL             $32.65
Median net PnL               +$16.15
Min / max                    -$30.52 / +$86.70
Win rate                     65.0%
Mean/std per session          0.569   (not annualized)
Mean fills / shares           153.5 / 14,366
Mean edge                    +0.122 bps per traded notional
Mean markout                 -0.060 ticks/share
Mean / worst max drawdown     $46.39 / $80.77
Kill switch                   0 / 20
```

The edge is thin and noisy: a 65% win rate over 20 one-minute synthetic sessions is **not** statistical evidence of a real edge.

### 5.3 Rebate sensitivity (20 seeds each)

```bash
dune exec hft -- monte-carlo -runs 20                         # +0.20 c/share rebate
dune exec hft -- monte-carlo -runs 20 -rebate-cents 0         # no rebate / no fee
dune exec hft -- monte-carlo -runs 20 -rebate-cents -0.2      # 0.20 c/share maker fee
```

| Fee assumption | Mean net PnL / session | Win rate | Mean edge (bps) |
|---|---:|---:|---:|
| Maker rebate +$0.002/share | +$18.56 | 65% | +0.122 |
| Zero rebate | −$10.17 | 35% | −0.078 |
| Maker fee −$0.002/share | −$38.90 | 10% | −0.278 |

In this synthetic market, rebates are the difference between profit and loss. Real HFT economics are similarly sensitive to fee tier, fill quality and adverse selection.

### 5.4 Latency sweep

```bash
dune exec hft -- latency-sweep -runs 50 -latencies-ms 0.5,1,2,5,10,20,50
```

| Reaction latency | Mean PnL | Std PnL | Win rate | Mean fills | Markout (ticks) | Mean edge (bps) | Worst DD | Kills |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.50 ms | +$7.14 | $47.61 | 58% | 153.4 | −0.071 | +0.042 | $186.93 | 0/50 |
| 1.00 ms | +$18.38 | $53.87 | 64% | 168.2 | −0.024 | +0.112 | $159.95 | 0/50 |
| 2.00 ms | +$23.10 | $60.84 | 72% | 193.9 | +0.020 | +0.124 | $133.26 | 0/50 |
| 5.00 ms | −$6.96 | $63.35 | 50% | 345.7 | −0.219 | −0.023 | $239.06 | 0/50 |
| 10.00 ms | +$28.30 | $70.91 | 70% | 439.6 | −0.098 | +0.063 | $186.07 | 0/50 |
| 20.00 ms | −$117.42 | $72.84 | 6% | 660.6 | −0.318 | −0.184 | $405.14 | 4/50 |
| 50.00 ms | −$170.36 | $105.41 | 4% | 605.4 | −0.468 | −0.332 | $548.01 | 25/50 |

Latency degradation is **not monotonic** in this simple model: slower updates leave stale quotes resting longer, which can increase fills and sometimes mean PnL at moderate latency while degrading markout and tail risk. At high latency (20–50 ms) the adverse selection dominates, PnL turns clearly negative, and the loss kill switch starts firing. Do not extrapolate this toy curve to a real venue; use paired-seed experiments and real queue/latency data.

---

## 6. Command reference

All commands accept the shared simulation flags below (defaults in parentheses). Use `-help` after any subcommand.

| Flag | Meaning |
|---|---|
| `-seed` (42) | PRNG seed |
| `-duration` (60.0) | Simulated seconds |
| `-capital` (1,000,000) | Reporting capital in USD (only used for return-on-capital) |
| `-feed-latency-ms` (0.2) | Market-data latency |
| `-order-latency-ms` (0.3) | Order/cancel gateway latency |
| `-trades-per-sec` (20.0) | Mean aggressive external trades per second |
| `-refresh-ms` (5.0) | Latent-value/background refresh interval |
| `-bg-half-spread-ticks` (1) | Background half-spread in ticks |
| `-bg-base-size` (600) | Background top-level size in shares |
| `-value-noise-ticks` (0.5) | Latent value noise std-dev per refresh, in ticks |
| `-rebate-cents` (0.2) | Maker rebate in cents/share (negative = fee) |
| `-quote-size` (100) | Base share size per side |
| `-quote-half-spread-ticks` (1.0) | Base half-spread of strategy quotes |
| `-microprice-weight` (0.2) | Microprice weight in fair value |
| `-flow-edge-ticks` (0.35) | Max fair-value tilt from flow |
| `-inventory-skew-ticks` (0.2) | Reservation skew per 100 shares inventory |
| `-max-position` (600) | Hard position limit in shares |
| `-max-loss` (250.0) | Kill-switch loss limit in USD |

Subcommands:

- `backtest` — one run, full metrics table.
- `monte-carlo -runs N` — per-seed table and summary.
- `latency-sweep -runs N -latencies-ms CSV` — splits total reaction latency 40% feed / 60% order.
- `capital [assumption flags]` — illustrative table plus a custom capital plan (defaults to the lean-prop assumptions). See `capital -help`.
- `paper -speed X` — runs the same simulator in Async-paced wall-clock time, sleeping between simulated 0.5 s chunks, and prints a live line; this is a **replay of the synthetic market**, not a live feed.

---

## 7. Tests

```bash
source scripts/env.sh
dune runtest
```

Inline tests cover:

- deterministic RNG behavior and bounds
- price-time priority, limit-price sweeps, cancel tombstones, post-only rejects, external-only BBO
- risk position/open-order/staleness/price-band/rate checks and kill switch
- strategy quote generation, fill accounting with rebates, inventory skew, loss kill switch, stale-data cancel/resume, flow tilting
- engine sanity and chunked-vs-continuous replay determinism
- drawdown calculation
- capital formulas, ruin cushion and scenario diagnostics
- analysis summary statistics

Tests build/run in the `dev` profile with warnings-as-errors enabled by Dune.

---

## 8. Sources and further reading

Regulatory and cost facts were checked in December 2026; verify current rules and tariffs before relying on them.

- FINRA Regulatory Notice 26-10 (new intraday margin standards replacing PDT rules): <https://www.finra.org/rules-guidance/notices/26-10>
- FINRA investor explainer on the new intraday margin requirements: <https://www.finra.org/investors/insights/intraday-margin-requirements>
- FINRA Regulatory Notice 26-11 (updated margin interpretations): <https://www.finra.org/rules-guidance/notices/26-11>
- HangukQuant Research, “What does it cost to run HFT ops?” (Dec 18, 2026): <https://www.research.hangukquant.com/p/what-does-it-cost-to-run-hft-ops>
- Trading Technology, “Market data feeds: cost and latency” (Nov 14, 2026): <https://tradingtechnology.org/news/market-data-feeds-measure-the-cost-of-every-tick>
- Trading Technology, “Colocation vs cloud costs for trading” (Nov 16, 2026): <https://tradingtechnology.org/news/colocation-vs-cloud-costs-for-trading>

These sources inform the cost/regulatory discussion only; they do not validate the strategy or any return assumption in this repository.
