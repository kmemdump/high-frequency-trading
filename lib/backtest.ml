open! Core

(** Convenience wrapper for one deterministic simulation run. *)

let default_capital_dollars = 100_000.0

let run_sim ?(capital_dollars = default_capital_dollars) config strategy_config risk_config =
  let sim = Engine.create config strategy_config risk_config ~capital_dollars in
  let end_time = Time_ns.add (Engine.start_time sim) config.Config.duration in
  Engine.run_until sim end_time;
  sim
;;

let run ?(capital_dollars = default_capital_dollars) config strategy_config risk_config =
  Engine.summary (run_sim ~capital_dollars config strategy_config risk_config)
;;

let%test_unit "backtest runs for the configured duration" =
  let config =
    { Config.default with
      seed = 3
    ; duration = Time_ns.Span.of_sec 3.0
    }
  in
  let strategy = { Strategy.Config.default with base_quote_size = 50 } in
  let risk = { Risk.Config.default with max_loss_dollars = 100.0 } in
  let metrics = run config strategy risk in
  [%test_eq: float] metrics.duration_sec 3.0;
  assert (Int.(metrics.orders_submitted > 0));
  assert (Int.(metrics.fill_count > 0))
;;
