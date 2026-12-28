open! Core

(** Capital planning for a trading strategy.

    "How much money do I need?" has two different answers:
    1. Break-even trading capital: enough capital that expected trading PnL
       covers fixed costs.  This is [fixed_cost_monthly / monthly_return_before_fixed].
    2. Total funding: break-even trading capital + a runway reserve for fixed
       costs + one-time setup, all before you have proven the edge is real.

    All inputs are user assumptions.  The numbers in [scenarios] are
    illustrative planning cases, not forecasts or promises.  In particular,
    [gross_edge_bps] and [monthly_turnover_x] must come from a validated,
    out-of-sample edge, not from a synthetic backtest. *)

module Assumptions = struct
  type t =
    { name : string
    ; trading_capital : float
      (* Planned or actual capital allocated to trading/inventory. *)
    ; gross_edge_bps : float
      (* Gross PnL per dollar of traded notional, in basis points. *)
    ; variable_cost_bps : float
      (* Fees + clearing + financing + slippage per dollar traded, bps. *)
    ; monthly_turnover_x : float
      (* Traded notional per month divided by trading capital. *)
    ; fixed_cost_monthly : float
      (* Infra, data, people, admin, compliance, etc. per month. *)
    ; regulatory_minimum : float
      (* Broker / clearing / regulator minimum equity or margin. *)
    ; max_inventory_notional : float
      (* Peak gross inventory that must be funded. *)
    ; one_time_setup : float
      (* Legal, hardware, integration, certification, audits. *)
    ; runway_months : float
      (* Months of fixed costs held outside trading capital. *)
    ; monthly_pnl_std_dollars : float
      (* Std. dev. of monthly trading PnL in USD, at the planned scale. *)
    ; target_ruin_probability : float
      (* Target probability of ever exhausting trading capital (0,1). *)
    }
  [@@deriving sexp]

  let validate t =
    let nonneg name x =
      if Float.(x < 0.0 || not (Float.is_finite x))
      then invalid_argf "Capital.Assumptions: %s must be finite and >= 0" name ()
    in
    if String.is_empty t.name then invalid_arg "Capital.Assumptions: empty name";
    if Float.(t.trading_capital <= 0.0)
    then invalid_arg "Capital.Assumptions: trading_capital must be > 0";
    List.iter
      [ "gross_edge_bps", t.gross_edge_bps
      ; "variable_cost_bps", t.variable_cost_bps
      ; "monthly_turnover_x", t.monthly_turnover_x
      ; "fixed_cost_monthly", t.fixed_cost_monthly
      ; "regulatory_minimum", t.regulatory_minimum
      ; "max_inventory_notional", t.max_inventory_notional
      ; "one_time_setup", t.one_time_setup
      ; "runway_months", t.runway_months
      ; "monthly_pnl_std_dollars", t.monthly_pnl_std_dollars
      ]
      ~f:(fun (name, x) -> nonneg name x);
    if Float.(
         not (t.target_ruin_probability > 0.0 && t.target_ruin_probability < 1.0))
    then invalid_arg "Capital.Assumptions: target_ruin_probability must be in (0,1)"
  ;;
end

type t =
  { assumptions : Assumptions.t
  ; net_edge_bps : float
  ; monthly_return_before_fixed : float
  ; expected_monthly_trading_pnl_at_plan : float
  ; expected_monthly_net_at_plan : float
  ; expected_monthly_net_return_at_plan_pct : float
  ; break_even_trading_capital : float option
  ; inventory_floor : float
  ; regulatory_floor : float
  ; ruin_capital : float option
  ; required_trading_capital : float option
  ; runway_reserve : float
  ; all_in_capital_at_plan : float
  ; total_required_to_break_even : float option
  ; plan_meets_required_trading_capital : bool
  ; shortfall_vs_required_trading_capital : float
  ; shortfall_vs_total_required : float
  }
[@@deriving sexp]

(** Monthly return before fixed costs, as a fraction (0.02 = 2%/month). *)
let monthly_return_before_fixed (a : Assumptions.t) =
  (a.monthly_turnover_x *. (a.gross_edge_bps -. a.variable_cost_bps)) /. 10_000.0
;;

(** Break-even trading capital from fixed costs and unit economics.  Returns
    [None] when the strategy cannot cover variable costs or has no turnover. *)
let break_even_trading_capital (a : Assumptions.t) =
  let r = monthly_return_before_fixed a in
  if Float.(r <= 0.0)
  then None
  else Some (a.fixed_cost_monthly /. r)
;;

(** Brownian-motion drawdown cushion.  If monthly trading PnL (before fixed
    costs) has mean [mu] and standard deviation [sigma], the probability of
    ever drawing down [C] from a positive drift is [exp(-2 mu C / sigma^2)].
    Solving for [C] gives [sigma^2 ln(1/p) / (2 mu)].  This assumes iid normal
    monthly PnL and is a sanity check, not a substitute for stress testing. *)
let ruin_cushion ~monthly_mean ~monthly_std ~target_probability =
  if Float.(
       monthly_mean > 0.0
       && monthly_std > 0.0
       && target_probability > 0.0
       && target_probability < 1.0)
  then
    Some
      ((monthly_std *. monthly_std *. Float.log (1.0 /. target_probability))
       /. (2.0 *. monthly_mean))
  else None
;;

let plan (a : Assumptions.t) =
  Assumptions.validate a;
  let net_edge_bps = a.gross_edge_bps -. a.variable_cost_bps in
  let monthly_return_before_fixed = monthly_return_before_fixed a in
  let expected_monthly_trading_pnl_at_plan =
    a.trading_capital *. monthly_return_before_fixed
  in
  let expected_monthly_net_at_plan =
    expected_monthly_trading_pnl_at_plan -. a.fixed_cost_monthly
  in
  let break_even_trading_capital = break_even_trading_capital a in
  let ruin_capital =
    ruin_cushion
      ~monthly_mean:expected_monthly_trading_pnl_at_plan
      ~monthly_std:a.monthly_pnl_std_dollars
      ~target_probability:a.target_ruin_probability
  in
  let required_trading_capital =
    match break_even_trading_capital with
    | None -> None
    | Some break_even ->
      let required =
        List.fold
          [ break_even
          ; a.max_inventory_notional
          ; a.regulatory_minimum
          ; Option.value ruin_capital ~default:0.0
          ]
          ~init:0.0
          ~f:Float.max
      in
      Some required
  in
  let runway_reserve = a.fixed_cost_monthly *. a.runway_months in
  let all_in_capital_at_plan =
    a.trading_capital +. runway_reserve +. a.one_time_setup
  in
  let total_required_to_break_even =
    Option.map required_trading_capital ~f:(fun required ->
      required +. runway_reserve +. a.one_time_setup)
  in
  let plan_meets_required_trading_capital =
    match required_trading_capital with
    | Some required -> Float.(a.trading_capital >= required)
    | None -> false
  in
  let shortfall_vs_required_trading_capital =
    match required_trading_capital with
    | Some required -> Float.max 0.0 (required -. a.trading_capital)
    | None -> 0.0
  in
  let shortfall_vs_total_required =
    match total_required_to_break_even with
    | Some required -> Float.max 0.0 (required -. all_in_capital_at_plan)
    | None -> 0.0
  in
  { assumptions = a
  ; net_edge_bps
  ; monthly_return_before_fixed
  ; expected_monthly_trading_pnl_at_plan
  ; expected_monthly_net_at_plan
  ; expected_monthly_net_return_at_plan_pct =
      if Float.(a.trading_capital > 0.0)
      then expected_monthly_net_at_plan /. a.trading_capital *. 100.0
      else 0.0
  ; break_even_trading_capital
  ; inventory_floor = a.max_inventory_notional
  ; regulatory_floor = a.regulatory_minimum
  ; ruin_capital
  ; required_trading_capital
  ; runway_reserve
  ; all_in_capital_at_plan
  ; total_required_to_break_even
  ; plan_meets_required_trading_capital
  ; shortfall_vs_required_trading_capital
  ; shortfall_vs_total_required
  }
;;

(** Illustrative planning cases.  Inputs are round, transparent assumptions so
    the reader can see how sensitive the answer is to edge, turnover, and
    fixed costs.  Replace them with your own out-of-sample estimates. *)
let home_crypto_maker =
  { Assumptions.name = "Home / crypto maker"
  ; trading_capital = 50_000.0
  ; gross_edge_bps = 1.20
  ; variable_cost_bps = 0.60
  ; monthly_turnover_x = 150.0
  ; fixed_cost_monthly = 750.0
  ; regulatory_minimum = 2_000.0
  ; max_inventory_notional = 25_000.0
  ; one_time_setup = 3_000.0
  ; runway_months = 12.0
  ; monthly_pnl_std_dollars = 3_000.0
  ; target_ruin_probability = 0.01
  }
;;

let lean_prop =
  { Assumptions.name = "Lean professional prop (broker-sponsored)"
  ; trading_capital = 1_000_000.0
  ; gross_edge_bps = 1.00
  ; variable_cost_bps = 0.50
  ; monthly_turnover_x = 400.0
  ; fixed_cost_monthly = 20_000.0
  ; regulatory_minimum = 100_000.0
  ; max_inventory_notional = 250_000.0
  ; one_time_setup = 25_000.0
  ; runway_months = 12.0
  ; monthly_pnl_std_dollars = 60_000.0
  ; target_ruin_probability = 0.01
  }
;;

let colo_hft_desk =
  { Assumptions.name = "Serious colo HFT desk (multi-venue)"
  ; trading_capital = 2_500_000.0
  ; gross_edge_bps = 0.90
  ; variable_cost_bps = 0.40
  ; monthly_turnover_x = 800.0
  ; fixed_cost_monthly = 80_000.0
  ; regulatory_minimum = 250_000.0
  ; max_inventory_notional = 750_000.0
  ; one_time_setup = 150_000.0
  ; runway_months = 18.0
  ; monthly_pnl_std_dollars = 120_000.0
  ; target_ruin_probability = 0.01
  }
;;

let scenarios = [ home_crypto_maker; lean_prop; colo_hft_desk ]

(* ------------------------------------------------------------------ *)
(* Tests                                                              *)
(* ------------------------------------------------------------------ *)

let approx a b = Float.(abs (a -. b) < 0.01)

let%test_unit "break-even capital follows fixed costs over monthly unit return" =
  let a =
    { home_crypto_maker with
      trading_capital = 100_000.0
    ; gross_edge_bps = 1.0
    ; variable_cost_bps = 0.2
    ; monthly_turnover_x = 100.0
    ; fixed_cost_monthly = 800.0
    ; max_inventory_notional = 10_000.0
    ; regulatory_minimum = 2_000.0
    ; monthly_pnl_std_dollars = 0.0
    }
  in
  let r = plan a in
  (* r_pre = 100 * 0.8bps = 0.008/month; 800 / 0.008 = 100,000. *)
  assert (approx r.monthly_return_before_fixed 0.008);
  [%test_eq: float option] r.break_even_trading_capital (Some 100_000.0);
  [%test_eq: float option] r.required_trading_capital (Some 100_000.0);
  assert (approx r.expected_monthly_trading_pnl_at_plan 800.0);
  assert (approx r.expected_monthly_net_at_plan 0.0);
  assert r.plan_meets_required_trading_capital
;;

let%test_unit "negative unit economics can never be scaled into profitability" =
  let a = { home_crypto_maker with gross_edge_bps = 0.3; variable_cost_bps = 0.6 } in
  let r = plan a in
  assert (Float.(r.net_edge_bps < 0.0));
  [%test_eq: float option] r.break_even_trading_capital None;
  [%test_eq: float option] r.required_trading_capital None;
  [%test_eq: float option] r.total_required_to_break_even None;
  assert (not r.plan_meets_required_trading_capital)
;;

let%test_unit "ruin cushion matches the Brownian drawdown formula" =
  let cushion = ruin_cushion ~monthly_mean:1_000.0 ~monthly_std:1_000.0 ~target_probability:0.01 in
  (* 1000^2 * ln(100) / 2000 = 2302.585... *)
  assert (approx (Option.value_exn cushion) 2_302.585);
  [%test_eq: float option]
    (ruin_cushion ~monthly_mean:(-1.0) ~monthly_std:1_000.0 ~target_probability:0.01)
    None
;;

let%test_unit "scenarios have sensible plan diagnostics" =
  let home = plan home_crypto_maker in
  assert (not home.plan_meets_required_trading_capital);
  assert (Float.(home.shortfall_vs_required_trading_capital > 0.0));
  assert (approx home.expected_monthly_net_at_plan (-300.0));
  let prop = plan lean_prop in
  assert (prop.plan_meets_required_trading_capital);
  assert (approx (Option.value_exn prop.total_required_to_break_even) 1_265_000.0);
  assert (approx prop.all_in_capital_at_plan 1_265_000.0);
  let colo = plan colo_hft_desk in
  assert (approx (Option.value_exn colo.required_trading_capital) 2_000_000.0);
  assert (approx (Option.value_exn colo.total_required_to_break_even) 3_590_000.0);
  assert (approx colo.expected_monthly_net_at_plan 20_000.0)
;;
