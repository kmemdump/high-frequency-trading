open! Core

(** Result of one simulation run.  All dollar figures are US dollars; markouts
    are quoted in ticks (cents) per share. *)
type t =
  { seed : int
  ; duration_sec : float
  ; feed_latency_ms : float
  ; order_latency_ms : float
  ; reaction_latency_ms : float
  ; capital_dollars : float
  ; net_pnl_dollars : float
  ; gross_pnl_dollars : float
  ; fees_paid_dollars : float
  ; return_on_capital_pct : float
  ; traded_notional_dollars : float
  ; edge_bps : float
  ; fill_count : int
  ; filled_shares : int
  ; buy_shares : int
  ; sell_shares : int
  ; orders_submitted : int
  ; orders_rejected_post_only : int
  ; cancels_confirmed : int
  ; risk_rejections : int
  ; final_position : int
  ; peak_long : int
  ; peak_short : int
  ; max_drawdown_dollars : float
  ; avg_markout_ticks : float option
  ; markout_fill_fraction : float
  ; kill_reason : string option
  }
[@@deriving sexp]

let return_on_capital_pct ~net_pnl_dollars ~capital_dollars =
  if Float.(capital_dollars > 0.0)
  then net_pnl_dollars /. capital_dollars *. 100.0
  else 0.0
;;

let edge_bps ~net_pnl_dollars ~traded_notional_dollars =
  if Float.(traded_notional_dollars > 0.0)
  then net_pnl_dollars /. traded_notional_dollars *. 10_000.0
  else 0.0
;;

(** Peak-to-trough decline of the sampled mark-to-market equity curve.  The
    initial peak is zero PnL, so starting in the red counts as drawdown. *)
let max_drawdown_dollars (samples : (Time_ns.t * float) list) =
  let peak, worst =
    List.fold samples ~init:(0.0, 0.0) ~f:(fun (peak, worst) (_, equity) ->
      let peak = Float.max peak equity in
      let drawdown = peak -. equity in
      peak, Float.max worst drawdown)
  in
  ignore (peak : float);
  worst
;;

let to_string m =
  String.concat
    ~sep:"\n"
    [ sprintf "seed=%d duration=%.1fs reaction_latency=%.3fms" m.seed m.duration_sec m.reaction_latency_ms
    ; sprintf
        "net_pnl=%s gross_pnl=%s fees_paid=%s return_on_capital=%.4f%%"
        (sprintf "$%.2f" m.net_pnl_dollars)
        (sprintf "$%.2f" m.gross_pnl_dollars)
        (sprintf "$%.2f" m.fees_paid_dollars)
        m.return_on_capital_pct
    ; sprintf
        "fills=%d shares=%d notional=$%.2f edge=%.3fbps max_dd=$%.2f"
        m.fill_count
        m.filled_shares
        m.traded_notional_dollars
        m.edge_bps
        m.max_drawdown_dollars
    ]
;;

let%test_unit "drawdown includes a negative start and later peaks" =
  let t0 = Time_ns.epoch in
  let samples =
    [ t0, -5.0
    ; Time_ns.add t0 (Time_ns.Span.of_sec 1.0), -10.0
    ; Time_ns.add t0 (Time_ns.Span.of_sec 2.0), 3.0
    ; Time_ns.add t0 (Time_ns.Span.of_sec 3.0), -4.0
    ]
  in
  [%test_eq: float] (max_drawdown_dollars samples) 10.0
;;
