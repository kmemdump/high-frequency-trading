open! Core

(** Monte Carlo and sensitivity analysis over deterministic seeds.

    A single 60-second synthetic session is one sample path, not evidence of an
    edge.  Running many seeds shows how much of the PnL is luck of the path. *)

type summary =
  { runs : int
  ; mean_net_pnl_dollars : float
  ; std_net_pnl_dollars : float
  ; median_net_pnl_dollars : float
  ; min_net_pnl_dollars : float
  ; max_net_pnl_dollars : float
  ; win_rate : float
  ; session_sharpe : float
  ; mean_fill_count : float
  ; mean_filled_shares : float
  ; mean_edge_bps : float
  ; mean_markout_ticks : float option
  ; mean_markout_fill_fraction : float
  ; mean_max_drawdown_dollars : float
  ; worst_max_drawdown_dollars : float
  ; mean_risk_rejections : float
  ; kills : int
  }
[@@deriving sexp]

let mean values =
  match values with
  | [] -> 0.0
  | _ ->
    List.fold values ~init:0.0 ~f:(+. ) /. Float.of_int (List.length values)
;;

let stdev values =
  match values with
  | [] | [ _ ] -> 0.0
  | _ ->
    let n = Float.of_int (List.length values) in
    let mu = mean values in
    let sumsq =
      List.fold values ~init:0.0 ~f:(fun acc x ->
        let d = x -. mu in
        acc +. (d *. d))
    in
    Float.sqrt (sumsq /. (n -. 1.0))
;;

let median values =
  match List.sort values ~compare:Float.compare with
  | [] -> 0.0
  | sorted ->
    let n = List.length sorted in
    if Int.(n % 2 = 1)
    then List.nth_exn sorted (n / 2)
    else (
      let a = List.nth_exn sorted ((n / 2) - 1) in
      let b = List.nth_exn sorted (n / 2) in
      (a +. b) /. 2.0)
;;

let summarize (results : Metrics.t list) =
  if List.is_empty results
  then invalid_arg "Analysis.summarize: need at least one run";
  let pnls = List.map results ~f:(fun m -> m.Metrics.net_pnl_dollars) in
  let mean_pnl = mean pnls in
  let std_pnl = stdev pnls in
  let markouts =
    List.filter_map results ~f:(fun m -> m.Metrics.avg_markout_ticks)
  in
  { runs = List.length results
  ; mean_net_pnl_dollars = mean_pnl
  ; std_net_pnl_dollars = std_pnl
  ; median_net_pnl_dollars = median pnls
  ; min_net_pnl_dollars = List.fold pnls ~init:Float.infinity ~f:Float.min
  ; max_net_pnl_dollars = List.fold pnls ~init:Float.neg_infinity ~f:Float.max
  ; win_rate =
      Float.of_int (List.count pnls ~f:(fun x -> Float.(x > 0.0)))
      /. Float.of_int (List.length pnls)
  ; session_sharpe = if Float.(std_pnl > 0.0) then mean_pnl /. std_pnl else 0.0
  ; mean_fill_count =
      mean (List.map results ~f:(fun m -> Float.of_int m.Metrics.fill_count))
  ; mean_filled_shares =
      mean (List.map results ~f:(fun m -> Float.of_int m.Metrics.filled_shares))
  ; mean_edge_bps = mean (List.map results ~f:(fun m -> m.Metrics.edge_bps))
  ; mean_markout_ticks = if List.is_empty markouts then None else Some (mean markouts)
  ; mean_markout_fill_fraction =
      mean (List.map results ~f:(fun m -> m.Metrics.markout_fill_fraction))
  ; mean_max_drawdown_dollars =
      mean (List.map results ~f:(fun m -> m.Metrics.max_drawdown_dollars))
  ; worst_max_drawdown_dollars =
      List.fold
        results
        ~init:0.0
        ~f:(fun acc m -> Float.max acc m.Metrics.max_drawdown_dollars)
  ; mean_risk_rejections =
      mean
        (List.map results ~f:(fun m -> Float.of_int m.Metrics.risk_rejections))
  ; kills =
      List.count results ~f:(fun m -> Option.is_some m.Metrics.kill_reason)
  }
;;

(** Split total reaction latency 40% market-data feed, 60% order gateway. *)
let with_reaction_latency_ms (config : Config.t) latency_ms =
  if Float.(latency_ms < 0.0)
  then invalid_arg "Analysis.with_reaction_latency_ms: negative latency";
  let total_sec = latency_ms /. 1_000.0 in
  { config with
    feed_latency = Time_ns.Span.of_sec (total_sec *. 0.4)
  ; order_latency = Time_ns.Span.of_sec (total_sec *. 0.6)
  }
;;

let run_many ~seeds (sim_config : Config.t) strategy_config risk_config ~capital_dollars =
  List.map seeds ~f:(fun seed ->
    let config = { sim_config with seed } in
    Backtest.run config strategy_config risk_config ~capital_dollars)
;;

let sweep_latency
  ~seeds
  ~latencies_ms
  (sim_config : Config.t)
  strategy_config
  risk_config
  ~capital_dollars
  =
  List.map latencies_ms ~f:(fun latency_ms ->
    let config = with_reaction_latency_ms sim_config latency_ms in
    let results =
      run_many ~seeds config strategy_config risk_config ~capital_dollars
    in
    latency_ms, summarize results)
;;

let seeds_from ~start count = List.init count ~f:(fun i -> start + i)

let%test_unit "summary statistics over two short runs" =
  let config =
    { Config.default with
      seed = 1
    ; duration = Time_ns.Span.of_sec 1.0
    }
  in
  let strategy = { Strategy.Config.default with base_quote_size = 50 } in
  let risk = { Risk.Config.default with max_loss_dollars = 100.0 } in
  let results = run_many ~seeds:[ 1; 2 ] config strategy risk ~capital_dollars:100_000.0 in
  let s = summarize results in
  [%test_eq: int] s.runs 2;
  assert (Float.is_finite s.mean_net_pnl_dollars);
  assert (Float.is_finite s.std_net_pnl_dollars);
  assert (Float.(s.win_rate >= 0.0 && s.win_rate <= 1.0));
  [%test_eq: float]
    (with_reaction_latency_ms Config.default 10.0 |> Config.reaction_latency |> Time_ns.Span.to_ms)
    10.0
;;
