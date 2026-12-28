open! Core
open! Async

(* OCaml HFT research workbench.

   Commands:
     backtest        one deterministic synthetic-market simulation
     monte-carlo     distribution of outcomes across seeds
     latency-sweep   PnL / markout sensitivity to reaction latency
     capital         capital calculator + illustrative plans
     paper           Async-paced "paper trading" replay of the simulator *)

type run_flags =
  { seed : int
  ; duration_sec : float
  ; capital_dollars : float
  ; feed_latency_ms : float
  ; order_latency_ms : float
  ; trades_per_sec : float
  ; refresh_ms : float
  ; bg_half_spread_ticks : int
  ; bg_base_size : int
  ; value_noise_ticks : float
  ; rebate_cents_per_share : float
  ; quote_size : int
  ; quote_half_spread_ticks : float
  ; microprice_weight : float
  ; flow_edge_ticks : float
  ; inventory_skew_ticks_per_100 : float
  ; max_position_shares : int
  ; max_loss_dollars : float
  }

let run_flags_param : run_flags Command.Param.t =
  let open Command.Let_syntax in
  let%map_open
    seed =
      flag_optional_with_default_doc "seed" int sexp_of_int ~default:42 ~doc:"int PRNG seed"
  and duration_sec =
    flag_optional_with_default_doc
      "duration"
      float
      sexp_of_float
      ~default:60.0
      ~doc:"float Simulated session length in seconds"
  and capital_dollars =
    flag_optional_with_default_doc
      "capital"
      float
      sexp_of_float
      ~default:1_000_000.0
      ~doc:"float Reporting capital in USD (used only for return-on-capital)"
  and feed_latency_ms =
    flag_optional_with_default_doc
      "feed-latency-ms"
      float
      sexp_of_float
      ~default:0.2
      ~doc:"float Market-data latency in milliseconds"
  and order_latency_ms =
    flag_optional_with_default_doc
      "order-latency-ms"
      float
      sexp_of_float
      ~default:0.3
      ~doc:"float Order/cancel gateway latency in milliseconds"
  and trades_per_sec =
    flag_optional_with_default_doc
      "trades-per-sec"
      float
      sexp_of_float
      ~default:20.0
      ~doc:"float Mean external aggressive trades per second"
  and refresh_ms =
    flag_optional_with_default_doc
      "refresh-ms"
      float
      sexp_of_float
      ~default:5.0
      ~doc:"float Latent-value / background quote refresh interval in ms"
  and bg_half_spread_ticks =
    flag_optional_with_default_doc
      "bg-half-spread-ticks"
      int
      sexp_of_int
      ~default:1
      ~doc:"int Background half-spread in ticks (1 tick = $0.01)"
  and bg_base_size =
    flag_optional_with_default_doc
      "bg-base-size"
      int
      sexp_of_int
      ~default:600
      ~doc:"int Background top-level resting size in shares"
  and value_noise_ticks =
    flag_optional_with_default_doc
      "value-noise-ticks"
      float
      sexp_of_float
      ~default:0.5
      ~doc:"float Latent mid-price noise std-dev per refresh, in ticks"
  and rebate_cents_per_share =
    flag_optional_with_default_doc
      "rebate-cents"
      float
      sexp_of_float
      ~default:0.2
      ~doc:"float Maker rebate in cents/share (negative = maker fee)"
  and quote_size =
    flag_optional_with_default_doc
      "quote-size"
      int
      sexp_of_int
      ~default:100
      ~doc:"int Base quote size in shares per side"
  and quote_half_spread_ticks =
    flag_optional_with_default_doc
      "quote-half-spread-ticks"
      float
      sexp_of_float
      ~default:1.0
      ~doc:"float Base half-spread of strategy quotes, in ticks"
  and microprice_weight =
    flag_optional_with_default_doc
      "microprice-weight"
      float
      sexp_of_float
      ~default:0.2
      ~doc:"float Weight on (microprice - mid) in fair value"
  and flow_edge_ticks =
    flag_optional_with_default_doc
      "flow-edge-ticks"
      float
      sexp_of_float
      ~default:0.35
      ~doc:"float Max fair-value tilt from order-flow imbalance, in ticks"
  and inventory_skew_ticks_per_100 =
    flag_optional_with_default_doc
      "inventory-skew-ticks"
      float
      sexp_of_float
      ~default:0.2
      ~doc:"float Reservation-price skew per 100 shares of inventory, in ticks"
  and max_position_shares =
    flag_optional_with_default_doc
      "max-position"
      int
      sexp_of_int
      ~default:600
      ~doc:"int Hard position limit in shares"
  and max_loss_dollars =
    flag_optional_with_default_doc
      "max-loss"
      float
      sexp_of_float
      ~default:250.0
      ~doc:"float Session kill-switch loss limit in USD"
  in
  { seed
  ; duration_sec
  ; capital_dollars
  ; feed_latency_ms
  ; order_latency_ms
  ; trades_per_sec
  ; refresh_ms
  ; bg_half_spread_ticks
  ; bg_base_size
  ; value_noise_ticks
  ; rebate_cents_per_share
  ; quote_size
  ; quote_half_spread_ticks
  ; microprice_weight
  ; flow_edge_ticks
  ; inventory_skew_ticks_per_100
  ; max_position_shares
  ; max_loss_dollars
  }
;;

let check_positive name x =
  if not (Float.is_finite x && Float.(x > 0.0))
  then invalid_argf "%s must be finite and > 0 (got %.6g)" name x ()
;;

let check_nonnegative name x =
  if not (Float.is_finite x && Float.(x >= 0.0))
  then invalid_argf "%s must be finite and >= 0 (got %.6g)" name x ()
;;

let configs_of_flags (f : run_flags) =
  check_positive "duration" f.duration_sec;
  check_positive "capital" f.capital_dollars;
  check_nonnegative "feed-latency-ms" f.feed_latency_ms;
  check_nonnegative "order-latency-ms" f.order_latency_ms;
  check_positive "trades-per-sec" f.trades_per_sec;
  check_positive "refresh-ms" f.refresh_ms;
  check_positive "value-noise-ticks" f.value_noise_ticks;
  let sim_config =
    { Hft.Config.default with
      seed = f.seed
    ; duration = Time_ns.Span.of_sec f.duration_sec
    ; feed_latency = Time_ns.Span.of_sec (f.feed_latency_ms /. 1_000.0)
    ; order_latency = Time_ns.Span.of_sec (f.order_latency_ms /. 1_000.0)
    ; mean_trade_interval = Time_ns.Span.of_sec (1.0 /. f.trades_per_sec)
    ; refresh_interval = Time_ns.Span.of_sec (f.refresh_ms /. 1_000.0)
    ; background_half_spread_ticks = f.bg_half_spread_ticks
    ; background_base_size = f.bg_base_size
    ; value_noise_ticks = f.value_noise_ticks
    }
  in
  let strategy_config =
    { Hft.Strategy.Config.default with
      base_quote_size = f.quote_size
    ; base_half_spread_ticks = f.quote_half_spread_ticks
    ; microprice_weight = f.microprice_weight
    ; flow_edge_ticks = f.flow_edge_ticks
    ; inventory_skew_ticks_per_100 = f.inventory_skew_ticks_per_100
    ; maker_rebate_cents_per_share = f.rebate_cents_per_share
    }
  in
  let risk_config =
    { Hft.Risk.Config.default with
      max_position_shares = f.max_position_shares
    ; max_loss_dollars = f.max_loss_dollars
    }
  in
  Hft.Config.validate sim_config;
  Hft.Strategy.Config.validate strategy_config;
  Hft.Risk.Config.validate risk_config;
  sim_config, strategy_config, risk_config
;;

let parse_csv_floats ~flag_name text =
  let parts =
    String.split text ~on:','
    |> List.map ~f:String.strip
    |> List.filter ~f:(fun s -> not (String.is_empty s))
  in
  if List.is_empty parts
  then invalid_argf "%s: expected a non-empty comma-separated list" flag_name ();
  List.map parts ~f:(fun part ->
    match Float.of_string_opt part with
    | Some x when Float.is_finite x -> x
    | _ -> invalid_argf "%s: cannot parse %S as a number" flag_name part ())
;;

let backtest_command =
  Command.basic
    ~summary:"Run one deterministic synthetic-market backtest"
    (let open Command.Let_syntax in
     let%map_open run = run_flags_param in
     fun () ->
       let sim_config, strategy_config, risk_config = configs_of_flags run in
       let metrics =
         Hft.Backtest.run
           sim_config
           strategy_config
           risk_config
           ~capital_dollars:run.capital_dollars
       in
       Hft.Report.print_backtest metrics)
;;

let monte_carlo_command =
  Command.basic
    ~summary:"Run the backtest across independent PRNG seeds"
    (let open Command.Let_syntax in
     let%map_open
       run = run_flags_param
     and runs =
       flag_optional_with_default_doc
         "runs"
         int
         sexp_of_int
         ~default:20
         ~doc:"int Number of independent sessions"
     in
     fun () ->
       if Int.(runs < 1) then invalid_arg "-runs must be >= 1";
       let sim_config, strategy_config, risk_config = configs_of_flags run in
       let seeds = Hft.Analysis.seeds_from ~start:run.seed runs in
       let results =
         Hft.Analysis.run_many
           ~seeds
           sim_config
           strategy_config
           risk_config
           ~capital_dollars:run.capital_dollars
       in
       Hft.Report.print_run_rows results;
       Hft.Report.print_monte_carlo_summary (Hft.Analysis.summarize results))
;;

let latency_sweep_command =
  Command.basic
    ~summary:"Sweep total reaction latency (feed latency + order latency)"
    (let open Command.Let_syntax in
     let%map_open
       run = run_flags_param
     and runs =
       flag_optional_with_default_doc
         "runs"
         int
         sexp_of_int
         ~default:5
         ~doc:"int Independent seeds per latency point"
     and latencies =
       flag_optional_with_default_doc
         "latencies-ms"
         string
         sexp_of_string
         ~default:"0.5,1,2,5,10,20"
         ~doc:"string Comma-separated total reaction latencies in ms"
     in
     fun () ->
       if Int.(runs < 1) then invalid_arg "-runs must be >= 1";
       let sim_config, strategy_config, risk_config = configs_of_flags run in
       let latencies_ms = parse_csv_floats ~flag_name:"-latencies-ms" latencies in
       List.iter latencies_ms ~f:(fun latency ->
         if Float.(latency < 0.0) then invalid_arg "-latencies-ms values must be >= 0");
       let seeds = Hft.Analysis.seeds_from ~start:run.seed runs in
       let rows =
         Hft.Analysis.sweep_latency
           ~seeds
           ~latencies_ms
           sim_config
           strategy_config
           risk_config
           ~capital_dollars:run.capital_dollars
       in
       Hft.Report.print_latency_sweep rows)
;;

let capital_command =
  Command.basic
    ~summary:"Show illustrative capital plans and evaluate custom assumptions"
    (let open Command.Let_syntax in
     let d = Hft.Capital.lean_prop in
     let%map_open
       name =
         flag_optional_with_default_doc
           "name"
           string
           sexp_of_string
           ~default:"Custom plan"
           ~doc:"string Label for the custom plan"
     and trading_capital =
       flag_optional_with_default_doc
         "trading-capital"
         float
         sexp_of_float
         ~default:d.trading_capital
         ~doc:"float Planned trading capital in USD"
     and gross_edge_bps =
       flag_optional_with_default_doc
         "gross-edge-bps"
         float
         sexp_of_float
         ~default:d.gross_edge_bps
         ~doc:"float Gross PnL per dollar traded, in bps"
     and variable_cost_bps =
       flag_optional_with_default_doc
         "variable-cost-bps"
         float
         sexp_of_float
         ~default:d.variable_cost_bps
         ~doc:"float Fees + slippage + financing per dollar traded, in bps"
     and turnover =
       flag_optional_with_default_doc
         "turnover-x"
         float
         sexp_of_float
         ~default:d.monthly_turnover_x
         ~doc:"float Traded notional per month divided by trading capital"
     and fixed_cost =
       flag_optional_with_default_doc
         "fixed-cost-monthly"
         float
         sexp_of_float
         ~default:d.fixed_cost_monthly
         ~doc:"float Fixed costs (infra, data, people, admin) per month in USD"
     and inventory =
       flag_optional_with_default_doc
         "inventory-notional"
         float
         sexp_of_float
         ~default:d.max_inventory_notional
         ~doc:"float Peak gross inventory notional in USD"
     and regulatory_minimum =
       flag_optional_with_default_doc
         "regulatory-minimum"
         float
         sexp_of_float
         ~default:d.regulatory_minimum
         ~doc:"float Broker/clearing/regulatory minimum equity in USD"
     and setup =
       flag_optional_with_default_doc
         "setup"
         float
         sexp_of_float
         ~default:d.one_time_setup
         ~doc:"float One-time setup cost in USD"
     and runway_months =
       flag_optional_with_default_doc
         "runway-months"
         float
         sexp_of_float
         ~default:d.runway_months
         ~doc:"float Months of fixed costs held in reserve"
     and monthly_pnl_std =
       flag_optional_with_default_doc
         "monthly-pnl-std"
         float
         sexp_of_float
         ~default:d.monthly_pnl_std_dollars
         ~doc:"float Estimated std-dev of monthly trading PnL in USD (0 disables ruin cushion)"
     and target_ruin =
       flag_optional_with_default_doc
         "target-ruin-prob"
         float
         sexp_of_float
         ~default:d.target_ruin_probability
         ~doc:"float Target probability of exhausting trading capital, in (0,1)"
     in
     fun () ->
       let plans = List.map Hft.Capital.scenarios ~f:Hft.Capital.plan in
       Hft.Report.print_capital_table plans;
       let custom_assumptions =
         { Hft.Capital.Assumptions.name
         ; trading_capital
         ; gross_edge_bps
         ; variable_cost_bps
         ; monthly_turnover_x = turnover
         ; fixed_cost_monthly = fixed_cost
         ; regulatory_minimum
         ; max_inventory_notional = inventory
         ; one_time_setup = setup
         ; runway_months
         ; monthly_pnl_std_dollars = monthly_pnl_std
         ; target_ruin_probability = target_ruin
         }
       in
       Hft.Report.print_capital_plan (Hft.Capital.plan custom_assumptions);
       printf
         "\nFormula: break-even trading capital = fixed_cost_monthly / (monthly_turnover_x * (gross_edge_bps - variable_cost_bps) / 10,000).\n";
       printf
         "All inputs are assumptions, not predictions.  Use out-of-sample net edge and include every real cost.\n")
;;

let paper_command =
  Command.async
    ~summary:"Replay the synthetic market in Async-paced wall-clock time"
    (let open Command.Let_syntax in
     let%map_open
       run = run_flags_param
     and speed =
       flag_optional_with_default_doc
         "speed"
         float
         sexp_of_float
         ~default:10.0
         ~doc:"float Simulated seconds per wall-clock second"
     in
     fun () ->
       check_positive "speed" speed;
       let sim_config, strategy_config, risk_config = configs_of_flags run in
       let sim =
         Hft.Engine.create
           sim_config
           strategy_config
           risk_config
           ~capital_dollars:run.capital_dollars
       in
       let start_time = Hft.Engine.start_time sim in
       let end_time = Time_ns.add start_time sim_config.duration in
       let chunk = Time_ns.Span.of_sec 0.5 in
       let print_progress () =
         let elapsed =
           Time_ns.Span.to_sec (Time_ns.diff (Hft.Engine.now sim) start_time)
         in
         printf
           "[paper] t=%6.2fs  pos=%+5d  pnl=%+10.2f  fills=%d\n"
           elapsed
           (Hft.Engine.position sim)
           (Hft.Engine.current_pnl_dollars sim)
           (Hft.Engine.fill_count sim);
         Out_channel.flush stdout
       in
       let rec loop () =
         let current = Hft.Engine.now sim in
         if Time_ns.(current >= end_time)
         then Deferred.unit
         else (
           let candidate = Time_ns.add current chunk in
           let target = if Time_ns.(candidate < end_time) then candidate else end_time in
           let step_sec = Time_ns.Span.to_sec (Time_ns.diff target current) in
           let wall_delay = Time_float.Span.of_sec (step_sec /. speed) in
           Deferred.bind (Clock.after wall_delay) ~f:(fun () ->
             Hft.Engine.run_until sim target;
             print_progress ();
             loop ()))
       in
       Deferred.bind (loop ()) ~f:(fun () ->
         Hft.Report.print_backtest (Hft.Engine.summary sim);
         Deferred.unit))
;;

let main_command =
  Command.group
    ~summary:"OCaml HFT research workbench: simulator, market maker, risk, capital planner"
    [ "backtest", backtest_command
    ; "monte-carlo", monte_carlo_command
    ; "latency-sweep", latency_sweep_command
    ; "capital", capital_command
    ; "paper", paper_command
    ]
;;

let () = Command_unix.run main_command
