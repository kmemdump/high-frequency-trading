open! Core

(** Human-readable terminal reports. *)

let group_thousands s =
  let len = String.length s in
  let buf = Buffer.create (len + (len / 3)) in
  for i = 0 to len - 1 do
    if Int.(i > 0 && (len - i) % 3 = 0) then Buffer.add_char buf ',';
    Buffer.add_char buf s.[i]
  done;
  Buffer.contents buf
;;

let money0 x =
  let sign = if Float.(x < 0.0) then "-" else "" in
  let units = Int.of_float (Float.round (Float.abs x)) in
  sprintf "%s$%s" sign (group_thousands (Int.to_string units))
;;

let money2 x =
  let sign = if Float.(x < 0.0) then "-" else "" in
  let cents = Int.of_float (Float.round (Float.abs x *. 100.0)) in
  sprintf "%s$%s.%02d" sign (group_thousands (Int.to_string (cents / 100))) (cents % 100)
;;

let signed_money2 x =
  if Float.(x < 0.0) then money2 x else "+" ^ money2 x
;;

let pct x = sprintf "%.3f%%" x
let bps x = sprintf "%+.3f bps" x
let ms x = sprintf "%.3f ms" x

let opt_money0 = function
  | None -> "not reachable*"
  | Some x -> money0 x
;;

let opt_ticks = function
  | None -> "n/a"
  | Some x -> sprintf "%+.3f" x
;;

let print_table ~headers (rows : string list list) =
  let ncols = List.length headers in
  let widths = Array.of_list (List.map headers ~f:String.length) in
  List.iter rows ~f:(fun row ->
    List.iteri row ~f:(fun i cell ->
      if Int.(i < ncols) then widths.(i) <- Int.max widths.(i) (String.length cell)));
  let print_row row =
    List.iteri row ~f:(fun i cell ->
      if Int.(i < ncols)
      then (
        if Int.(i > 0) then printf "  ";
        let width = widths.(i) in
        let padding = Int.max 0 (width - String.length cell) in
        printf "%s%s" cell (String.make padding ' ')));
    printf "\n"
  in
  print_row headers;
  Array.iter widths ~f:(fun width -> printf "%s" (String.make width '-'));
  printf "\n";
  List.iter rows ~f:print_row
;;

let print_kv (rows : (string * string) list) =
  print_table ~headers:[ "Metric"; "Value" ] (List.map rows ~f:(fun (k, v) -> [ k; v ]))
;;

let print_backtest (m : Metrics.t) =
  printf "\n=== Backtest summary (synthetic simulation, not live results) ===\n";
  print_kv
    [ "Seed", Int.to_string m.seed
    ; "Duration", sprintf "%.1f s" m.duration_sec
    ; ( "Reaction latency"
      , sprintf
          "%.3f ms (feed %.3f ms + order %.3f ms)"
          m.reaction_latency_ms
          m.feed_latency_ms
          m.order_latency_ms )
    ; "Reporting capital", money0 m.capital_dollars
    ; "Net PnL (mark-to-market)", signed_money2 m.net_pnl_dollars
    ; "Gross trading PnL", signed_money2 m.gross_pnl_dollars
    ; "Fees paid (negative = net rebate)", signed_money2 m.fees_paid_dollars
    ; "Return on reporting capital", pct m.return_on_capital_pct
    ; "Traded notional", money0 m.traded_notional_dollars
    ; "Edge per traded notional", bps m.edge_bps
    ; "Fills / filled shares", sprintf "%d / %d" m.fill_count m.filled_shares
    ; "Buy / sell shares", sprintf "%d / %d" m.buy_shares m.sell_shares
    ; "Final inventory", sprintf "%+d shares" m.final_position
    ; ( "Peak inventory"
      , sprintf "long %d / short %d shares" m.peak_long m.peak_short )
    ; "Max drawdown (100 ms marks)", money2 m.max_drawdown_dollars
    ; ( "Average 100 ms markout"
      , sprintf
          "%s ticks/share (%.1f%% of filled shares marked)"
          (opt_ticks m.avg_markout_ticks)
          (m.markout_fill_fraction *. 100.0) )
    ; "Orders submitted", Int.to_string m.orders_submitted
    ; "Cancels confirmed", Int.to_string m.cancels_confirmed
    ; "Post-only rejects", Int.to_string m.orders_rejected_post_only
    ; "Pre-trade risk rejects", Int.to_string m.risk_rejections
    ; ( "Kill switch"
      , Option.value m.kill_reason ~default:"not triggered" )
    ];
  printf
    "Note: final inventory is marked at the external mid; no forced-liquidation cost is included.\n"
;;

let print_capital_table (plans : Capital.t list) =
  printf "\n=== Illustrative capital plans (assumptions matter more than the point estimates) ===\n";
  let headers =
    [ "Scenario"
    ; "Plan capital"
    ; "Break-even trading"
    ; "Required trading"
    ; "All-in at plan"
    ; "Total to B/E"
    ; "Net/month at plan"
    ; "Meets?"
    ]
  in
  let rows =
    List.map plans ~f:(fun p ->
      [ p.Capital.assumptions.name
      ; money0 p.assumptions.trading_capital
      ; opt_money0 p.break_even_trading_capital
      ; opt_money0 p.required_trading_capital
      ; money0 p.all_in_capital_at_plan
      ; opt_money0 p.total_required_to_break_even
      ; signed_money2 p.expected_monthly_net_at_plan
      ; if p.plan_meets_required_trading_capital then "yes" else "no"
      ])
  in
  print_table ~headers rows;
  List.iter plans ~f:(fun p ->
    let a = p.Capital.assumptions in
    printf
      "- %s: net edge %.2f bps, turnover %.0fx/month, pre-fixed return %.2f%%/month, fixed %s/month, ruin cushion %s, runway reserve %s.\n"
      a.name
      p.net_edge_bps
      a.monthly_turnover_x
      (p.monthly_return_before_fixed *. 100.0)
      (money0 a.fixed_cost_monthly)
      (opt_money0 p.ruin_capital)
      (money0 p.runway_reserve));
  printf
    "* 'not reachable' means variable costs meet or exceed gross edge, so no amount of capital makes the strategy profitable.\n"
;;

let print_capital_plan (p : Capital.t) =
  let a = p.Capital.assumptions in
  printf "\n=== Capital plan: %s ===\n" a.name;
  print_kv
    [ "Planned trading capital", money0 a.trading_capital
    ; "Gross edge / variable cost", sprintf "%.3f / %.3f bps" a.gross_edge_bps a.variable_cost_bps
    ; "Net edge", sprintf "%.3f bps" p.net_edge_bps
    ; "Monthly turnover", sprintf "%.0fx capital" a.monthly_turnover_x
    ; "Return before fixed costs", sprintf "%.4f%% / month" (p.monthly_return_before_fixed *. 100.0)
    ; "Expected trading PnL at plan", signed_money2 p.expected_monthly_trading_pnl_at_plan ^ " / month"
    ; "Fixed costs", money0 a.fixed_cost_monthly ^ " / month"
    ; "Expected net PnL at plan", signed_money2 p.expected_monthly_net_at_plan ^ " / month"
    ; "Expected net return at plan", pct p.expected_monthly_net_return_at_plan_pct ^ " / month"
    ; "Break-even trading capital", opt_money0 p.break_even_trading_capital
    ; "Inventory floor", money0 p.inventory_floor
    ; "Regulatory / broker floor", money0 p.regulatory_floor
    ; ( sprintf "Ruin cushion (target %.2f%%)" (a.target_ruin_probability *. 100.0)
      , opt_money0 p.ruin_capital )
    ; "Required trading capital", opt_money0 p.required_trading_capital
    ; "Runway reserve", sprintf "%s (%.0f months of fixed costs)" (money0 p.runway_reserve) a.runway_months
    ; "One-time setup", money0 a.one_time_setup
    ; "All-in capital at plan", money0 p.all_in_capital_at_plan
    ; "Total required to break even", opt_money0 p.total_required_to_break_even
    ; "Plan meets required trading capital", if p.plan_meets_required_trading_capital then "yes" else "no"
    ; "Shortfall vs required trading capital", money0 p.shortfall_vs_required_trading_capital
    ; "Shortfall vs total required", money0 p.shortfall_vs_total_required
    ]
;;

let print_run_rows (results : Metrics.t list) =
  let headers =
    [ "Seed"
    ; "Net PnL"
    ; "Ret %"
    ; "Fills"
    ; "Shares"
    ; "Edge bps"
    ; "Markout"
    ; "Max DD"
    ; "Kill"
    ]
  in
  let rows =
    List.map results ~f:(fun m ->
      [ Int.to_string m.seed
      ; signed_money2 m.net_pnl_dollars
      ; sprintf "%.3f" m.return_on_capital_pct
      ; Int.to_string m.fill_count
      ; Int.to_string m.filled_shares
      ; sprintf "%+.3f" m.edge_bps
      ; opt_ticks m.avg_markout_ticks
      ; money2 m.max_drawdown_dollars
      ; (match m.kill_reason with
         | None -> "-"
         | Some reason -> reason)
      ])
  in
  print_table ~headers rows
;;

let print_monte_carlo_summary (s : Analysis.summary) =
  printf "\n=== Monte Carlo summary across independent seeds ===\n";
  print_kv
    [ "Runs", Int.to_string s.runs
    ; "Mean net PnL / session", signed_money2 s.mean_net_pnl_dollars
    ; "Std. dev. net PnL", money2 s.std_net_pnl_dollars
    ; "Median net PnL", signed_money2 s.median_net_pnl_dollars
    ; "Min / max net PnL", sprintf "%s / %s" (signed_money2 s.min_net_pnl_dollars) (signed_money2 s.max_net_pnl_dollars)
    ; "Win rate", sprintf "%.1f%%" (s.win_rate *. 100.0)
    ; "Mean/std per session (not annualized)", sprintf "%.3f" s.session_sharpe
    ; "Mean fills / shares", sprintf "%.1f / %.1f" s.mean_fill_count s.mean_filled_shares
    ; "Mean edge (per traded notional)", bps s.mean_edge_bps
    ; "Mean markout", opt_ticks s.mean_markout_ticks ^ " ticks/share"
    ; "Mean markout coverage", sprintf "%.1f%%" (s.mean_markout_fill_fraction *. 100.0)
    ; "Mean / worst max drawdown", sprintf "%s / %s" (money2 s.mean_max_drawdown_dollars) (money2 s.worst_max_drawdown_dollars)
    ; "Mean pre-trade risk rejects", sprintf "%.1f" s.mean_risk_rejections
    ; "Runs hitting kill switch", sprintf "%d / %d" s.kills s.runs
    ]
;;

let print_latency_sweep (rows : (float * Analysis.summary) list) =
  printf "\n=== Reaction-latency sweep ===\n";
  let headers =
    [ "Latency ms"
    ; "Mean PnL"
    ; "Std PnL"
    ; "Win rate"
    ; "Mean fills"
    ; "Markout"
    ; "Mean edge bps"
    ; "Worst DD"
    ; "Kills"
    ]
  in
  let table_rows =
    List.map rows ~f:(fun (latency_ms, s) ->
      [ sprintf "%.2f" latency_ms
      ; signed_money2 s.Analysis.mean_net_pnl_dollars
      ; money2 s.std_net_pnl_dollars
      ; sprintf "%.0f%%" (s.win_rate *. 100.0)
      ; sprintf "%.1f" s.mean_fill_count
      ; opt_ticks s.mean_markout_ticks
      ; sprintf "%+.3f" s.mean_edge_bps
      ; money2 s.worst_max_drawdown_dollars
      ; sprintf "%d/%d" s.kills s.runs
      ])
  in
  print_table ~headers table_rows
;;
