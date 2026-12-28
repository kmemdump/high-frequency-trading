open! Core
open Types

(** Market-making strategy.

    Edge model (deliberately simple and interpretable):
    - Fair value = external mid + microprice tilt + order-flow tilt.
      The microprice tilt uses the size imbalance at the BBO.  The flow tilt is
      an exponentially decayed, prior-shrunk signed-volume EWMA of aggressive
      external trades.
    - Reservation price = fair value - inventory skew.  Long inventory pushes
      both quotes down and shrinks the bid; short inventory does the opposite.
    - Spread = base half-spread + volatility widening + toxicity widening.
      Strong one-sided flow shrinks the quote on the side that would be
      adversely selected (selling into strong buying, or buying into strong
      selling).
    - Orders are post-only at the exchange.  The strategy never crosses the
      external BBO, so it is always a maker.

    The module is a deterministic state machine.  [on_feed], [on_fill], and
    [on_sample] return [action list] values; the engine is responsible for
    delaying those actions by order latency and delivering them to the exchange.
    This separation makes the strategy easy to unit test without a simulator. *)
module Config = struct
  type t =
    { base_quote_size : int
    ; min_quote_size : int
    ; max_quote_size : int
    ; base_half_spread_ticks : float
    ; max_half_spread_ticks : float
    ; microprice_weight : float
    ; flow_weight : float
    ; flow_edge_ticks : float
    ; flow_decay_tau : Time_ns.Span.t
    ; flow_prior_shares : float
    ; inventory_skew_ticks_per_100 : float
    ; inventory_size_skew : float
    ; volatility_widen_coeff : float
    ; vol_ema_alpha : float
    ; toxicity_threshold : float
    ; toxicity_widen_ticks : float
    ; toxicity_size_cut : float
    ; maker_rebate_cents_per_share : float
    ; taker_fee_cents_per_share : float
    }
  [@@deriving sexp]

  let default =
    { base_quote_size = 100
    ; min_quote_size = 10
    ; max_quote_size = 200
    ; base_half_spread_ticks = 1.0
    ; max_half_spread_ticks = 2.5
    ; microprice_weight = 0.20
    ; flow_weight = 1.0
    ; flow_edge_ticks = 0.35
    ; flow_decay_tau = Time_ns.Span.of_sec 0.020
    ; flow_prior_shares = 250.0
    ; inventory_skew_ticks_per_100 = 0.20
    ; inventory_size_skew = 0.60
    ; volatility_widen_coeff = 0.50
    ; vol_ema_alpha = 0.05
    ; toxicity_threshold = 0.55
    ; toxicity_widen_ticks = 0.5
    ; toxicity_size_cut = 0.70
    ; maker_rebate_cents_per_share = 0.20
    ; taker_fee_cents_per_share = 0.30
    }
  ;;

  let validate c =
    let finite_nonneg name x =
      if not (Float.is_finite x && Float.(x >= 0.0))
      then invalid_argf "Strategy.Config: %s must be finite and >= 0" name ()
    in
    if Int.(c.min_quote_size <= 0) then invalid_arg "Strategy.Config: min_quote_size <= 0";
    if Int.(c.base_quote_size < c.min_quote_size)
    then invalid_arg "Strategy.Config: base_quote_size < min_quote_size";
    if Int.(c.max_quote_size < c.min_quote_size)
    then invalid_arg "Strategy.Config: max_quote_size < min_quote_size";
    if not (Float.(c.base_half_spread_ticks > 0.0))
    then invalid_arg "Strategy.Config: base_half_spread_ticks <= 0";
    if not (Float.(c.max_half_spread_ticks >= c.base_half_spread_ticks))
    then invalid_arg "Strategy.Config: max_half_spread_ticks < base_half_spread_ticks";
    finite_nonneg "microprice_weight" c.microprice_weight;
    finite_nonneg "flow_weight" c.flow_weight;
    finite_nonneg "flow_edge_ticks" c.flow_edge_ticks;
    finite_nonneg "inventory_skew_ticks_per_100" c.inventory_skew_ticks_per_100;
    finite_nonneg "volatility_widen_coeff" c.volatility_widen_coeff;
    finite_nonneg "toxicity_widen_ticks" c.toxicity_widen_ticks;
    if not (Float.(c.flow_prior_shares > 0.0))
    then invalid_arg "Strategy.Config: flow_prior_shares <= 0";
    if not (Time_ns.Span.(c.flow_decay_tau > zero))
    then invalid_arg "Strategy.Config: flow_decay_tau <= 0";
    if not (Float.(c.inventory_size_skew >= 0.0 && c.inventory_size_skew <= 1.0))
    then invalid_arg "Strategy.Config: inventory_size_skew must be in [0, 1]";
    if not (Float.(c.vol_ema_alpha > 0.0 && c.vol_ema_alpha <= 1.0))
    then invalid_arg "Strategy.Config: vol_ema_alpha must be in (0, 1]";
    if not (Float.(c.toxicity_threshold >= 0.0 && c.toxicity_threshold < 1.0))
    then invalid_arg "Strategy.Config: toxicity_threshold must be in [0, 1)";
    if not (Float.(c.toxicity_size_cut >= 0.0 && c.toxicity_size_cut <= 1.0))
    then invalid_arg "Strategy.Config: toxicity_size_cut must be in [0, 1]";
    if not (Float.is_finite c.maker_rebate_cents_per_share)
    then invalid_arg "Strategy.Config: maker_rebate_cents_per_share is not finite";
    if not (Float.is_finite c.taker_fee_cents_per_share)
    then invalid_arg "Strategy.Config: taker_fee_cents_per_share is not finite"
  ;;
end

type action =
  | Submit of
      { client_id : int
      ; side : Side.t
      ; price : int
      ; size : int
      }
  | Cancel of { client_id : int }
[@@deriving sexp, compare, equal]

type live_order =
  { client_id : int
  ; side : Side.t
  ; price : int
  ; size : int
  ; mutable filled : int
  }

type t =
  { config : Config.t
  ; risk : Risk.t
  ; orders : (int, live_order) Hashtbl.t
  ; mutable position : int
  ; mutable cash_cents : float
  ; mutable bid_quote : int option
  ; mutable ask_quote : int option
  ; mutable next_client_id : int
  ; mutable bbo : Bbo.t option
  ; mutable last_feed_time : Time_ns.t option
  ; mutable prev_flow_time : Time_ns.t option
  ; mutable flow_signed : float
  ; mutable flow_abs : float
  ; mutable flow_imbalance : float
  ; mutable vol_ema : float
  ; mutable last_mid : float option
  ; mutable fair_value : float option
  ; mutable risk_rejections : int
  }

let create config ~risk =
  { config
  ; risk
  ; orders = Hashtbl.create (module Int)
  ; position = 0
  ; cash_cents = 0.0
  ; bid_quote = None
  ; ask_quote = None
  ; next_client_id = 1
  ; bbo = None
  ; last_feed_time = None
  ; prev_flow_time = None
  ; flow_signed = 0.0
  ; flow_abs = 0.0
  ; flow_imbalance = 0.0
  ; vol_ema = 0.0
  ; last_mid = None
  ; fair_value = None
  ; risk_rejections = 0
  }
;;

(* ------------------------------------------------------------------ *)
(* Accessors                                                          *)
(* ------------------------------------------------------------------ *)

let position t = t.position
let cash_cents t = t.cash_cents
let risk_rejections t = t.risk_rejections
let kill_reason t = Risk.kill_reason t.risk
let fair_value t = t.fair_value
let flow_imbalance t = t.flow_imbalance
let live_order_count t = Hashtbl.length t.orders
let bbo t = t.bbo

let mark_cents t =
  match t.bbo with
  | None -> None
  | Some bbo -> Some (Bbo.mid bbo)
;;

let equity_cents t =
  match mark_cents t with
  | None -> t.cash_cents
  | Some mark -> t.cash_cents +. (Float.of_int t.position *. mark)
;;

let pnl_dollars t = equity_cents t /. 100.0

let fee_cents t (exec : Execution.t) =
  (* Positive = fee paid; negative = rebate received. *)
  match exec.liquidity with
  | Maker -> -.t.config.maker_rebate_cents_per_share *. Float.of_int exec.qty
  | Taker -> t.config.taker_fee_cents_per_share *. Float.of_int exec.qty
;;

(* ------------------------------------------------------------------ *)
(* Order bookkeeping                                                  *)
(* ------------------------------------------------------------------ *)

let remaining order = order.size - order.filled

let option_int_equal a b =
  match a, b with
  | None, None -> true
  | Some a, Some b -> Int.equal a b
  | _ -> false
;;

let clear_quote_refs t client_id =
  if option_int_equal t.bid_quote (Some client_id) then t.bid_quote <- None;
  if option_int_equal t.ask_quote (Some client_id) then t.ask_quote <- None
;;

let open_shares_excluding t ~exclude_bid ~exclude_ask =
  let is_excluded id =
    option_int_equal exclude_bid (Some id) || option_int_equal exclude_ask (Some id)
  in
  Hashtbl.fold t.orders ~init:(0, 0) ~f:(fun ~key ~data (buy, sell) ->
    if is_excluded key
    then buy, sell
    else (
      match data.side with
      | Side.Buy -> buy + remaining data, sell
      | Side.Sell -> buy, sell + remaining data))
;;

let fresh_client_id t =
  let id = t.next_client_id in
  t.next_client_id <- id + 1;
  id
;;

let clamp_float lo hi x = Float.max lo (Float.min hi x)

(* ------------------------------------------------------------------ *)
(* Quote construction                                                 *)
(* ------------------------------------------------------------------ *)

(** Compute the desired (price, size) quotes.  [None] means pull that side. *)
let compute_targets t ~now =
  match t.bbo with
  | None -> None, None
  | Some bbo ->
    let cfg = t.config in
    let stale =
      match t.last_feed_time with
      | None -> true
      | Some last_feed ->
        Time_ns.Span.(
          Time_ns.diff now last_feed > t.risk.Risk.config.max_stale_feed)
    in
    if Risk.is_killed t.risk || stale
    then None, None
    else (
      let mid = Bbo.mid bbo in
      let micro = Bbo.microprice bbo in
      let flow = t.flow_imbalance in
      let fair =
        mid
        +. (cfg.microprice_weight *. (micro -. mid))
        +. (cfg.flow_weight *. cfg.flow_edge_ticks *. flow)
      in
      t.fair_value <- Some fair;
      let max_position = t.risk.Risk.config.max_position_shares in
      let reservation =
        fair
        -. (cfg.inventory_skew_ticks_per_100
            *. (Float.of_int t.position /. 100.0))
      in
      (* Toxicity in [0, 1]: how far the flow signal is beyond the threshold. *)
      let toxicity =
        clamp_float
          0.0
          1.0
          ((Float.abs flow -. cfg.toxicity_threshold)
           /. Float.max 0.01 (1.0 -. cfg.toxicity_threshold))
      in
      let half_spread =
        Float.min
          cfg.max_half_spread_ticks
          (cfg.base_half_spread_ticks
           +. (cfg.volatility_widen_coeff *. t.vol_ema)
           +. (cfg.toxicity_widen_ticks *. toxicity))
      in
      let spread_ticks =
        Int.max 1 (Int.of_float (Float.round_up (2.0 *. half_spread)))
      in
      let half_actual = Float.of_int spread_ticks /. 2.0 in
      let raw_bid = Int.of_float (Float.round (reservation -. half_actual)) in
      let raw_ask = raw_bid + spread_ticks in
      (* Never cross the external reference book. *)
      let bid_price = Int.min raw_bid (bbo.ask_price - 1) in
      let ask_price = Int.max raw_ask (bbo.bid_price + 1) in
      let bid_price_opt, ask_price_opt =
        if Int.(bid_price < ask_price) then Some bid_price, Some ask_price else None, None
      in
      (* Inventory skew of sizes, plus toxicity reduction on the side that
         would be adversely selected by informed flow. *)
      let inv_ratio =
        clamp_float
          (-1.0)
          1.0
          (Float.of_int t.position /. Float.of_int max_position)
      in
      let inv_size = cfg.inventory_size_skew *. inv_ratio in
      let bid_tox =
        if Float.(flow < 0.0) then 1.0 -. (cfg.toxicity_size_cut *. toxicity) else 1.0
      in
      let ask_tox =
        if Float.(flow > 0.0) then 1.0 -. (cfg.toxicity_size_cut *. toxicity) else 1.0
      in
      let base = Float.of_int cfg.base_quote_size in
      let bid_desired =
        Int.of_float (Float.round_down (base *. (1.0 -. inv_size) *. bid_tox))
      in
      let ask_desired =
        Int.of_float (Float.round_down (base *. (1.0 +. inv_size) *. ask_tox))
      in
      (* Position capacity after the currently quoted orders are cancelled. *)
      let base_buy, base_sell =
        open_shares_excluding
          t
          ~exclude_bid:t.bid_quote
          ~exclude_ask:t.ask_quote
      in
      let buy_capacity = max_position - t.position - base_buy in
      let sell_capacity = max_position + t.position - base_sell in
      let finalize price_opt desired capacity =
        match price_opt with
        | None -> None
        | Some price ->
          let desired =
            Int.min desired (Int.min cfg.max_quote_size t.risk.Risk.config.max_order_size)
          in
          let size = Int.min desired capacity in
          if Int.(size < cfg.min_quote_size) then None else Some (price, size)
      in
      finalize bid_price_opt bid_desired buy_capacity, finalize ask_price_opt ask_desired sell_capacity)
;;

(** Reconcile desired quotes with live orders, emitting cancels before new
    orders.  Exposure for risk checks excludes the two currently quoted orders
    because their cancels arrive before the new submits at the exchange. *)
let sync_quotes t ~now ~bid_target ~ask_target =
  let actions = ref [] in
  let emit_cancel client_id =
    Risk.record_message t.risk ~now;
    actions := Cancel { client_id } :: !actions
  in
  let old_bid = t.bid_quote in
  let old_ask = t.ask_quote in
  let keep_or_cancel side ref_id target =
    match ref_id with
    | None -> None
    | Some id ->
      (match Hashtbl.find t.orders id with
       | None ->
         (match side with
          | Side.Buy -> t.bid_quote <- None
          | Side.Sell -> t.ask_quote <- None);
         None
       | Some order ->
         (match target with
          | Some (price, size)
            when Int.equal order.price price && Int.equal (remaining order) size ->
            Some order
          | _ ->
            emit_cancel id;
            (match side with
             | Side.Buy -> t.bid_quote <- None
             | Side.Sell -> t.ask_quote <- None);
            None))
  in
  let bid_keep = keep_or_cancel Side.Buy old_bid bid_target in
  let ask_keep = keep_or_cancel Side.Sell old_ask ask_target in
  let base_buy, base_sell =
    open_shares_excluding t ~exclude_bid:old_bid ~exclude_ask:old_ask
  in
  let open_buy =
    ref
      (base_buy
       +
       match bid_keep with
       | Some order -> remaining order
       | None -> 0)
  in
  let open_sell =
    ref
      (base_sell
       +
       match ask_keep with
       | Some order -> remaining order
       | None -> 0)
  in
  let reference_mid =
    match t.bbo with
    | Some bbo -> Bbo.mid bbo
    | None -> 0.0
  in
  let last_feed_time = Option.value t.last_feed_time ~default:now in
  let try_submit side target =
    match target with
    | Some (price, size) ->
      (match
         Risk.check_order
           t.risk
           ~now
           ~side
           ~price
           ~size
           ~position:t.position
           ~open_buy_shares:!open_buy
           ~open_sell_shares:!open_sell
           ~reference_mid
           ~last_feed_time
       with
       | Error _ -> t.risk_rejections <- t.risk_rejections + 1
       | Ok () ->
         let client_id = fresh_client_id t in
         let order = { client_id; side; price; size; filled = 0 } in
         Hashtbl.set t.orders ~key:client_id ~data:order;
         (match side with
          | Side.Buy ->
            t.bid_quote <- Some client_id;
            open_buy := !open_buy + size
          | Side.Sell ->
            t.ask_quote <- Some client_id;
            open_sell := !open_sell + size);
         Risk.record_message t.risk ~now;
         actions := Submit { client_id; side; price; size } :: !actions)
    | None -> ()
  in
  (match bid_target, bid_keep with
   | Some _, None -> try_submit Side.Buy bid_target
   | _ -> ());
  (match ask_target, ask_keep with
   | Some _, None -> try_submit Side.Sell ask_target
   | _ -> ());
  List.rev !actions
;;

let recompute_and_sync t ~now =
  let bid_target, ask_target = compute_targets t ~now in
  sync_quotes t ~now ~bid_target ~ask_target
;;

let cancel_quoted_orders t ~now =
  let actions = ref [] in
  let cancel_ref = function
    | None -> ()
    | Some client_id ->
      (match Hashtbl.find t.orders client_id with
       | None -> ()
       | Some _ ->
         Risk.record_message t.risk ~now;
         actions := Cancel { client_id } :: !actions)
  in
  cancel_ref t.bid_quote;
  cancel_ref t.ask_quote;
  t.bid_quote <- None;
  t.ask_quote <- None;
  List.rev !actions
;;

(* ------------------------------------------------------------------ *)
(* Events                                                             *)
(* ------------------------------------------------------------------ *)

let check_kill_switch t =
  match t.bbo with
  | None -> false
  | Some _ -> Risk.check_loss t.risk ~pnl_dollars:(pnl_dollars t)
;;

let update_signal t ~now (feed : Feed_update.t) =
  let cfg = t.config in
  t.bbo <- Some feed.bbo;
  t.last_feed_time <- Some now;
  let mid = Bbo.mid feed.bbo in
  let tau = Float.max 1e-6 (Time_ns.Span.to_sec cfg.flow_decay_tau) in
  let decay =
    match t.prev_flow_time with
    | None -> 1.0
    | Some prev ->
      let dt = Float.max 0.0 (Time_ns.Span.to_sec (Time_ns.diff now prev)) in
      Float.exp (-.dt /. tau)
  in
  t.prev_flow_time <- Some now;
  t.flow_signed <- t.flow_signed *. decay;
  t.flow_abs <- t.flow_abs *. decay;
  (match feed.trade with
   | None -> ()
   | Some trade ->
     let signed = Float.of_int (Side.sign trade.aggressor * trade.size) in
     t.flow_signed <- t.flow_signed +. signed;
     t.flow_abs <- t.flow_abs +. Float.of_int trade.size);
  t.flow_imbalance <-
    t.flow_signed /. (t.flow_abs +. Float.max 0.0 cfg.flow_prior_shares);
  (match t.last_mid with
   | None -> ()
   | Some last_mid ->
     let alpha = clamp_float 0.0 1.0 cfg.vol_ema_alpha in
     t.vol_ema <-
       ((1.0 -. alpha) *. t.vol_ema) +. (alpha *. Float.abs (mid -. last_mid)));
  t.last_mid <- Some mid
;;

let on_feed t ~now (feed : Feed_update.t) =
  update_signal t ~now feed;
  ignore (check_kill_switch t : bool);
  recompute_and_sync t ~now
;;

let on_fill t ~now (exec : Execution.t) =
  let fee = fee_cents t exec in
  let notional = Float.of_int (exec.price * exec.qty) in
  let cash_flow =
    match exec.side with
    | Side.Buy -> -.notional
    | Side.Sell -> notional
  in
  t.cash_cents <- t.cash_cents +. cash_flow -. fee;
  t.position <- t.position + (Side.sign exec.side * exec.qty);
  (match Hashtbl.find t.orders exec.client_id with
   | None -> ()
   | Some order ->
     order.filled <- order.filled + exec.qty;
     if Int.(order.filled >= order.size)
     then (
       Hashtbl.remove t.orders exec.client_id;
       clear_quote_refs t exec.client_id));
  ignore (check_kill_switch t : bool);
  recompute_and_sync t ~now
;;

(** Exchange confirmed a cancel; the order is no longer live. *)
let on_cancel t ~client_id =
  Hashtbl.remove t.orders client_id;
  clear_quote_refs t client_id
;;

(** Exchange rejected a post-only order because it would have crossed. *)
let on_reject t ~client_id =
  Hashtbl.remove t.orders client_id;
  clear_quote_refs t client_id
;;

(** Periodic heartbeat (also called from the simulator's sample clock).
    Trips the loss kill switch if needed and pulls quotes on stale data. *)
let on_sample t ~now =
  ignore (check_kill_switch t : bool);
  let stale =
    match t.last_feed_time with
    | None -> true
    | Some last_feed ->
      Time_ns.Span.(
        Time_ns.diff now last_feed > t.risk.Risk.config.max_stale_feed)
  in
  if Risk.is_killed t.risk || stale
  then cancel_quoted_orders t ~now
  else []
;;

(* ------------------------------------------------------------------ *)
(* Tests                                                              *)
(* ------------------------------------------------------------------ *)

let test_risk ?(max_loss_dollars = 1_000.0) () =
  Risk.create { Risk.Config.default with max_loss_dollars }
;;

let test_bbo bid_price bid_size ask_price ask_size =
  { Bbo.bid_price; bid_size; ask_price; ask_size }
;;

let submitted_orders actions =
  List.filter_map actions ~f:(function
    | Submit { side; price; size; client_id } -> Some (client_id, side, price, size)
    | Cancel _ -> None)
;;

let%test_unit "first flat-feed update submits a two-sided post-only quote inside the spread" =
  let risk = test_risk () in
  let strategy = create Config.default ~risk in
  let now = Time_ns.epoch in
  let bbo = test_bbo 9_998 500 10_002 500 in
  let actions = on_feed strategy ~now { bbo; trade = None } in
  let subs = submitted_orders actions in
  [%test_eq: int] (List.length subs) 2;
  List.iter subs ~f:(fun (_, side, price, size) ->
    assert (Int.(size > 0));
    match side with
    | Side.Buy ->
      assert (Int.(price < 10_002));
      assert (Int.(price < 10_000 + 1))
    | Side.Sell ->
      assert (Int.(price > 9_998));
      assert (Int.(price > 10_000 - 2)));
  let bid = Option.value_exn (List.find subs ~f:(fun (_, s, _, _) -> Side.equal s Side.Buy)) in
  let ask = Option.value_exn (List.find subs ~f:(fun (_, s, _, _) -> Side.equal s Side.Sell)) in
  let _, _, bp, _ = bid in
  let _, _, ap, _ = ask in
  assert (Int.(bp < ap));
  [%test_eq: int option] strategy.bid_quote (Some 1);
  [%test_eq: int option] strategy.ask_quote (Some 2)
;;

let%test_unit "fill accounting includes maker rebate and inventory skews new quotes" =
  let risk = test_risk () in
  let strategy = create Config.default ~risk in
  let now = Time_ns.epoch in
  let bbo = test_bbo 9_998 500 10_002 500 in
  ignore (on_feed strategy ~now { bbo; trade = None } : action list);
  let bid_id = Option.value_exn strategy.bid_quote in
  let ask_id = Option.value_exn strategy.ask_quote in
  let fill : Execution.t =
    { client_id = bid_id; side = Buy; price = 9_999; qty = 100; liquidity = Maker }
  in
  let actions = on_fill strategy ~now:(Time_ns.add now (Time_ns.Span.of_sec 0.001)) fill in
  (* -9999*100 cents + 0.20*100 cents rebate + 10000*100 mark = +120 cents. *)
  [%test_eq: float] (Float.round (equity_cents strategy)) 120.0;
  [%test_eq: int] (position strategy) 100;
  (* Long inventory: bid size shrinks, ask size grows and is replaced. *)
  let subs = submitted_orders actions in
  let bid_sub = List.find_exn subs ~f:(fun (_, s, _, _) -> Side.equal s Side.Buy) in
  let ask_sub = List.find_exn subs ~f:(fun (_, s, _, _) -> Side.equal s Side.Sell) in
  let _, _, _, bid_size = bid_sub in
  let _, _, _, ask_size = ask_sub in
  assert (Int.(bid_size < ask_size));
  assert (Int.(bid_size < 100));
  assert (Int.(ask_size > 100));
  let cancels =
    List.filter_map actions ~f:(function
      | Cancel { client_id } -> Some client_id
      | Submit _ -> None)
  in
  assert (List.mem cancels ask_id ~equal:Int.equal);
  ignore bid_id
;;

let%test_unit "loss limit kills the strategy and emits only cancels" =
  let risk = test_risk ~max_loss_dollars:10.0 () in
  let strategy = create Config.default ~risk in
  let now = Time_ns.epoch in
  let bbo = test_bbo 9_998 500 10_002 500 in
  ignore (on_feed strategy ~now { bbo; trade = None } : action list);
  let bid_id = Option.value_exn strategy.bid_quote in
  let fill : Execution.t =
    { client_id = bid_id
    ; side = Buy
    ; price = 10_050
    ; qty = 100
    ; liquidity = Maker
    }
  in
  let actions = on_fill strategy ~now:(Time_ns.add now (Time_ns.Span.of_sec 0.001)) fill in
  assert (Risk.is_killed risk);
  assert (Float.(pnl_dollars strategy < -10.0));
  assert (List.for_all actions ~f:(function Cancel _ -> true | Submit _ -> false));
  let later = Time_ns.add now (Time_ns.Span.of_sec 0.005) in
  let actions2 = on_feed strategy ~now:later { bbo; trade = None } in
  assert (List.is_empty actions2)
;;

let%test_unit "stale data pulls quotes and a fresh update resumes them" =
  let risk = test_risk () in
  let strategy = create Config.default ~risk in
  let t0 = Time_ns.epoch in
  let bbo = test_bbo 9_998 500 10_002 500 in
  ignore (on_feed strategy ~now:t0 { bbo; trade = None } : action list);
  assert (Option.is_some strategy.bid_quote);
  let stale_time = Time_ns.add t0 (Time_ns.Span.of_sec 1.0) in
  let stale_actions = on_sample strategy ~now:stale_time in
  assert (not (List.is_empty stale_actions));
  assert (List.for_all stale_actions ~f:(function Cancel _ -> true | Submit _ -> false));
  assert (Option.is_none strategy.bid_quote);
  assert (Option.is_none strategy.ask_quote);
  let fresh_actions = on_feed strategy ~now:stale_time { bbo; trade = None } in
  assert (List.length (submitted_orders fresh_actions) = 2)
;;

let%test_unit "strong buy flow tilts fair value up and shrinks the ask" =
  let risk = test_risk () in
  let strategy = create Config.default ~risk in
  let t0 = Time_ns.epoch in
  let bbo = test_bbo 9_998 500 10_002 500 in
  ignore (on_feed strategy ~now:t0 { bbo; trade = None } : action list);
  let actions =
    on_feed
      strategy
      ~now:(Time_ns.add t0 (Time_ns.Span.of_sec 0.001))
      { bbo
      ; trade = Some { Trade.price = 10_002; size = 800; aggressor = Buy }
      }
  in
  assert (Float.(flow_imbalance strategy > 0.5));
  let fair = Option.value_exn (fair_value strategy) in
  assert (Float.(fair > 10_000.0));
  let cancels =
    List.filter_map actions ~f:(function
      | Cancel { client_id } -> Some client_id
      | Submit _ -> None)
  in
  let subs = submitted_orders actions in
  assert (not (List.is_empty cancels));
  List.iter subs ~f:(fun (_, side, _, size) ->
    match side with
    | Side.Buy -> assert (Int.(size = 100))
    | Side.Sell -> assert (Int.(size < 100)))
;;
