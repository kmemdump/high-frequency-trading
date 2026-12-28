open! Core
open Types

(** Discrete-event simulation engine.

    The engine ties together four clocks:
    - external market events (background quote refreshes and aggressive trades);
    - market-data latency (external BBO updates reach the strategy late);
    - order latency (strategy submits/cancels reach the exchange late);
    - measurement events (equity samples and post-fill markouts).

    Everything is deterministic for a given seed and configuration.  The engine
    is deliberately a research tool: the "exchange" is an in-process price-time
    priority book and the external order flow is synthetic.  See README.md for
    the boundary between what is modelled and what is not. *)

type submit_request =
  { client_id : int
  ; side : Side.t
  ; price : int
  ; size : int
  }
[@@deriving sexp, compare, equal]

type fill_record =
  { seq : int
  ; time : Time_ns.t
  ; client_id : int
  ; side : Side.t
  ; price : int
  ; qty : int
  ; liquidity : Liquidity.t
  ; mutable markout_ticks : float option
  }

type event =
  | Refresh_external
  | External_market
  | Strategy_submit of submit_request
  | Strategy_cancel of { client_id : int }
  | Feed_delivery of Feed_update.t
  | Markout of { fill_seq : int }
  | Sample

module Event_key = struct
  type t = Time_ns.t * int

  let compare (t1, s1) (t2, s2) =
    let by_time = Time_ns.compare t1 t2 in
    if Int.(by_time <> 0) then by_time else Int.compare s1 s2
  ;;
end

module Event_map = Stdlib.Map.Make (Event_key)

type t =
  { sim_config : Config.t
  ; strategy_config : Strategy.Config.t
  ; risk_config : Risk.Config.t
  ; capital_dollars : float
  ; start_time : Time_ns.t
  ; mutable now : Time_ns.t
  ; mutable events : event Event_map.t
  ; mutable next_seq : int
  ; rng : Rng.t
  ; book : Book.t
  ; risk : Risk.t
  ; strategy : Strategy.t
  ; mutable next_exchange_id : int
  ; client_to_exchange : (int, int) Hashtbl.t
  ; exchange_to_client : (int, int) Hashtbl.t
  ; mutable bg_orders : (Side.t * int * int) list
  ; mutable bg_center : int option
  ; mutable latent_value : float
  ; mutable pressure : float
  ; mutable last_published_bbo : Bbo.t option
  ; mutable fills_rev : fill_record list
  ; fills_by_seq : (int, fill_record) Hashtbl.t
  ; mutable next_fill_seq : int
  ; mutable equity_samples_rev : (Time_ns.t * float) list
  ; mutable orders_submitted : int
  ; mutable orders_rejected_post_only : int
  ; mutable cancels_confirmed : int
  ; mutable total_fee_cents : float
  ; mutable filled_shares : int
  ; mutable buy_shares : int
  ; mutable sell_shares : int
  ; mutable traded_notional_cents : float
  ; mutable peak_long : int
  ; mutable peak_short : int
  ; mutable markout_quantity : int
  ; mutable markout_weighted_ticks : float
  }

let fresh_exchange_id sim =
  let id = sim.next_exchange_id in
  sim.next_exchange_id <- id + 1;
  id
;;

let schedule sim ~at event =
  let seq = sim.next_seq in
  sim.next_seq <- seq + 1;
  sim.events <- Event_map.add (at, seq) event sim.events
;;

let schedule_actions sim ~now actions =
  let cfg = sim.sim_config in
  List.iter actions ~f:(function
    | Strategy.Submit { client_id; side; price; size } ->
      sim.orders_submitted <- sim.orders_submitted + 1;
      let request = { client_id; side; price; size } in
      schedule
        sim
        ~at:(Time_ns.add now cfg.order_latency)
        (Strategy_submit request)
    | Strategy.Cancel { client_id } ->
      schedule sim ~at:(Time_ns.add now cfg.order_latency) (Strategy_cancel { client_id }))
;;

let external_mark_cents sim =
  match Book.external_bbo sim.book with
  | Some bbo -> Bbo.mid bbo
  | None ->
    (match Strategy.bbo sim.strategy with
     | Some bbo -> Bbo.mid bbo
     | None -> sim.sim_config.initial_mid)
;;

let current_equity_cents sim =
  Strategy.cash_cents sim.strategy
  +. (Float.of_int (Strategy.position sim.strategy) *. external_mark_cents sim)
;;

let current_pnl_dollars sim = current_equity_cents sim /. 100.0
let now sim = sim.now
let start_time sim = sim.start_time

let record_fill sim ~now (exec : Execution.t) =
  let seq = sim.next_fill_seq in
  sim.next_fill_seq <- seq + 1;
  let record =
    { seq
    ; time = now
    ; client_id = exec.client_id
    ; side = exec.side
    ; price = exec.price
    ; qty = exec.qty
    ; liquidity = exec.liquidity
    ; markout_ticks = None
    }
  in
  sim.fills_rev <- record :: sim.fills_rev;
  Hashtbl.set sim.fills_by_seq ~key:seq ~data:record;
  schedule
    sim
    ~at:(Time_ns.add now sim.sim_config.markout_horizon)
    (Markout { fill_seq = seq })
;;

(** A strategy resting order was filled by an incoming external order (either
    an aggressive market order or a background limit order crossing the book). *)
let handle_strategy_maker_fill sim ~now ~maker_id ~side ~price ~qty =
  match Hashtbl.find sim.exchange_to_client maker_id with
  | None -> ()
  | Some client_id ->
    let exec = { Execution.client_id; side; price; qty; liquidity = Maker } in
    let fee = Strategy.fee_cents sim.strategy exec in
    sim.total_fee_cents <- sim.total_fee_cents +. fee;
    sim.filled_shares <- sim.filled_shares + qty;
    (match side with
     | Side.Buy -> sim.buy_shares <- sim.buy_shares + qty
     | Side.Sell -> sim.sell_shares <- sim.sell_shares + qty);
    sim.traded_notional_cents <-
      sim.traded_notional_cents +. Float.of_int (price * qty);
    if not (Book.mem_order sim.book maker_id)
    then (
      Hashtbl.remove sim.exchange_to_client maker_id;
      Hashtbl.remove sim.client_to_exchange client_id);
    let actions = Strategy.on_fill sim.strategy ~now exec in
    schedule_actions sim ~now actions;
    let position = Strategy.position sim.strategy in
    sim.peak_long <- Int.max sim.peak_long position;
    sim.peak_short <- Int.max sim.peak_short (-position);
    record_fill sim ~now exec
;;

let process_strategy_maker_fills sim ~now (fills : Book.fill list) =
  List.iter fills ~f:(fun (fill : Book.fill) ->
    if Owner.equal fill.maker_owner Owner.Ours
    then
      handle_strategy_maker_fill
        sim
        ~now
        ~maker_id:fill.maker_id
        ~side:fill.maker_side
        ~price:fill.price
        ~qty:fill.qty)
;;

(** Submit one background order and return its exchange id. *)
let submit_background_order sim ~now ~side ~price ~size =
  let id = fresh_exchange_id sim in
  (match
     Book.submit_limit sim.book ~id ~side ~price ~size ~owner:External ~post_only:false
   with
   | Book.Post_only_rejected -> assert false
   | Book.Accepted { fills; remaining = _ } ->
     process_strategy_maker_fills sim ~now fills);
  id
;;

(** The background market maker quotes a ladder around latent value.  Displayed
    sizes lean with pressure, giving the strategy a real microprice signal.

    Queue priority matters: background orders at unchanged prices are *kept*
    across refreshes (instead of being cancelled and re-entered every 5 ms).
    Only price-level changes trigger a full re-quote; depleted levels are
    replenished behind existing orders.  This is what makes joining the BBO
    behind the background queue behave like queueing in a real book. *)
let background_size sim ~side ~level =
  let cfg = sim.sim_config in
  let p_for_size = Float.max (-1.2) (Float.min 1.2 sim.pressure) in
  let skew = cfg.background_size_skew *. p_for_size in
  let factor =
    match side with
    | Side.Buy -> Float.max 0.25 (Float.min 1.75 (1.0 +. skew))
    | Side.Sell -> Float.max 0.25 (Float.min 1.75 (1.0 -. skew))
  in
  let depth_factor = 1.0 +. (cfg.background_depth_size_step *. Float.of_int level) in
  Int.max
    1
    (Int.of_float
       (Float.round
          (Float.of_int cfg.background_base_size *. depth_factor *. factor)))
;;

let rebuild_background_quotes sim ~now ~center =
  let cfg = sim.sim_config in
  List.iter sim.bg_orders ~f:(fun (_, _, id) -> ignore (Book.cancel sim.book id : bool));
  sim.bg_orders <- [];
  for level = 0 to cfg.background_levels - 1 do
    let bid_price = center - cfg.background_half_spread_ticks - level in
    let ask_price = center + cfg.background_half_spread_ticks + level in
    let bid_size = background_size sim ~side:Side.Buy ~level in
    let ask_size = background_size sim ~side:Side.Sell ~level in
    let bid_id = submit_background_order sim ~now ~side:Side.Buy ~price:bid_price ~size:bid_size in
    let ask_id = submit_background_order sim ~now ~side:Side.Sell ~price:ask_price ~size:ask_size in
    sim.bg_orders <-
      (Side.Buy, bid_price, bid_id) :: (Side.Sell, ask_price, ask_id) :: sim.bg_orders
  done;
  sim.bg_center <- Some center
;;

let replenish_background_quotes sim ~now ~center =
  let cfg = sim.sim_config in
  sim.bg_orders
  <- List.filter sim.bg_orders ~f:(fun (_, _, id) -> Book.mem_order sim.book id);
  for level = 0 to cfg.background_levels - 1 do
    let consider side price =
      let present =
        List.exists sim.bg_orders ~f:(fun (existing_side, existing_price, _) ->
          Side.equal side existing_side && Int.equal price existing_price)
      in
      if not present
      then (
        let size = background_size sim ~side ~level in
        let id = submit_background_order sim ~now ~side ~price ~size in
        sim.bg_orders <- (side, price, id) :: sim.bg_orders)
    in
    consider Side.Buy (center - cfg.background_half_spread_ticks - level);
    consider Side.Sell (center + cfg.background_half_spread_ticks + level)
  done
;;

(** Re-quote only when latent value has moved clearly away from the currently
    quoted center (a hysteresis band avoids flickering around half-ticks).
    Otherwise keep existing orders and replenish depleted levels behind the
    queue.  This models a slower liquidity provider and makes queue position
    meaningful. *)
let refresh_background_quotes sim ~now =
  let cfg = sim.sim_config in
  let target_center =
    match sim.bg_center with
    | Some previous
      when Float.(
             abs (sim.latent_value -. Float.of_int previous)
             <= cfg.background_repricing_band) ->
      previous
    | _ -> Int.of_float (Float.round sim.latent_value)
  in
  match sim.bg_center with
  | Some previous when Int.equal previous target_center ->
    replenish_background_quotes sim ~now ~center:target_center
  | _ -> rebuild_background_quotes sim ~now ~center:target_center
;;

let evolve_latent sim =
  let cfg = sim.sim_config in
  let rho = cfg.pressure_rho in
  let shock_scale = Float.sqrt (Float.max 0.0 (1.0 -. (rho *. rho))) in
  let raw_pressure =
    (rho *. sim.pressure) +. (shock_scale *. cfg.pressure_sigma *. Rng.normal sim.rng)
  in
  let pressure =
    Float.max (-.cfg.pressure_clip) (Float.min cfg.pressure_clip raw_pressure)
  in
  sim.pressure <- pressure;
  let drift = cfg.value_drift_per_refresh *. pressure in
  let noise = cfg.value_noise_ticks *. Rng.normal sim.rng in
  sim.latent_value <- Float.max 100.0 (sim.latent_value +. drift +. noise)
;;

(** Publish a reference-BBO update to the strategy, after feed latency.
    [force] is used when a trade print accompanies an unchanged BBO. *)
let publish_feed sim ~now ~trade ~force =
  match Book.external_bbo sim.book with
  | None -> ()
  | Some bbo ->
    let changed =
      match sim.last_published_bbo with
      | None -> true
      | Some previous -> not (Bbo.equal previous bbo)
    in
    if force || changed
    then (
      sim.last_published_bbo <- Some bbo;
      schedule
        sim
        ~at:(Time_ns.add now sim.sim_config.feed_latency)
        (Feed_delivery { bbo; trade }))
;;

let handle_refresh sim ~now =
  let cfg = sim.sim_config in
  evolve_latent sim;
  refresh_background_quotes sim ~now;
  publish_feed sim ~now ~trade:None ~force:false;
  schedule
    sim
    ~at:(Time_ns.add now cfg.refresh_interval)
    Refresh_external
;;

let handle_external_market sim ~now =
  let cfg = sim.sim_config in
  let logit = cfg.flow_trade_bias *. sim.pressure in
  let p_buy = 1.0 /. (1.0 +. Float.exp (-.logit)) in
  let side = if Rng.bernoulli sim.rng p_buy then Side.Buy else Side.Sell in
  let u = Rng.float01 sim.rng in
  let span = cfg.trade_size_max - cfg.trade_size_min + 1 in
  let fraction = Float.( ** ) u cfg.trade_size_exponent in
  let offset = Int.of_float (Float.round_down (fraction *. Float.of_int span)) in
  let size = cfg.trade_size_min + Int.min (span - 1) (Int.max 0 offset) in
  let fills, remaining =
    Book.match_incoming sim.book ~taker_side:side ~limit_price:None ~size
  in
  let filled = size - remaining in
  if Int.(filled > 0)
  then (
    process_strategy_maker_fills sim ~now fills;
    let notional =
      List.fold fills ~init:0.0 ~f:(fun acc (fill : Book.fill) ->
        acc +. Float.of_int (fill.price * fill.qty))
    in
    let vwap = Int.of_float (Float.round (notional /. Float.of_int filled)) in
    publish_feed
      sim
      ~now
      ~trade:(Some { Trade.price = vwap; size = filled; aggressor = side })
      ~force:true);
  let mean_sec = Time_ns.Span.to_sec cfg.mean_trade_interval in
  let delay = Time_ns.Span.of_sec (Rng.exponential sim.rng ~mean:mean_sec) in
  schedule sim ~at:(Time_ns.add now delay) External_market
;;

let handle_strategy_submit sim ~now:_ (request : submit_request) =
  let exchange_id = fresh_exchange_id sim in
  match
    Book.submit_limit
      sim.book
      ~id:exchange_id
      ~side:request.side
      ~price:request.price
      ~size:request.size
      ~owner:Ours
      ~post_only:true
  with
  | Book.Post_only_rejected ->
    sim.orders_rejected_post_only <- sim.orders_rejected_post_only + 1;
    Strategy.on_reject sim.strategy ~client_id:request.client_id
  | Book.Accepted _ ->
    (* Post-only accepted orders never match immediately; they rest. *)
    Hashtbl.set sim.client_to_exchange ~key:request.client_id ~data:exchange_id;
    Hashtbl.set sim.exchange_to_client ~key:exchange_id ~data:request.client_id
;;

let handle_strategy_cancel sim ~now ~client_id =
  ignore now;
  match Hashtbl.find sim.client_to_exchange client_id with
  | None -> ()
  | Some exchange_id ->
    Hashtbl.remove sim.client_to_exchange client_id;
    Hashtbl.remove sim.exchange_to_client exchange_id;
    if Book.cancel sim.book exchange_id
    then sim.cancels_confirmed <- sim.cancels_confirmed + 1;
    Strategy.on_cancel sim.strategy ~client_id
;;

let handle_feed_delivery sim ~now update =
  let actions = Strategy.on_feed sim.strategy ~now update in
  schedule_actions sim ~now actions
;;

let handle_markout sim ~now:_ = function
  | Markout { fill_seq } ->
    (match Hashtbl.find sim.fills_by_seq fill_seq with
     | None -> ()
     | Some fill ->
       if Option.is_none fill.markout_ticks
       then (
         let mid = external_mark_cents sim in
         let markout =
           match fill.side with
           | Side.Buy -> mid -. Float.of_int fill.price
           | Side.Sell -> Float.of_int fill.price -. mid
         in
         fill.markout_ticks <- Some markout;
         sim.markout_quantity <- sim.markout_quantity + fill.qty;
         sim.markout_weighted_ticks <-
           sim.markout_weighted_ticks +. (markout *. Float.of_int fill.qty)))
  | _ -> ()
;;

let handle_sample sim ~now =
  let actions = Strategy.on_sample sim.strategy ~now in
  schedule_actions sim ~now actions;
  sim.equity_samples_rev <- (now, current_equity_cents sim /. 100.0) :: sim.equity_samples_rev;
  schedule
    sim
    ~at:(Time_ns.add now sim.sim_config.sample_interval)
    Sample
;;

let handle_event sim ~now = function
  | Refresh_external -> handle_refresh sim ~now
  | External_market -> handle_external_market sim ~now
  | Strategy_submit request -> handle_strategy_submit sim ~now request
  | Strategy_cancel { client_id } -> handle_strategy_cancel sim ~now ~client_id
  | Feed_delivery update -> handle_feed_delivery sim ~now update
  | Markout _ as event -> handle_markout sim ~now event
  | Sample -> handle_sample sim ~now
;;

let create sim_config strategy_config risk_config ~capital_dollars =
  Config.validate sim_config;
  Strategy.Config.validate strategy_config;
  Risk.Config.validate risk_config;
  if Float.(capital_dollars <= 0.0)
  then invalid_arg "Engine.create: capital_dollars must be positive";
  let start_time = Time_ns.epoch in
  let risk = Risk.create risk_config in
  let strategy = Strategy.create strategy_config ~risk in
  let sim =
    { sim_config
    ; strategy_config
    ; risk_config
    ; capital_dollars
    ; start_time
    ; now = start_time
    ; events = Event_map.empty
    ; next_seq = 1
    ; rng = Rng.create sim_config.seed
    ; book = Book.create ()
    ; risk
    ; strategy
    ; next_exchange_id = 1
    ; client_to_exchange = Hashtbl.create (module Int)
    ; exchange_to_client = Hashtbl.create (module Int)
    ; bg_orders = []
    ; bg_center = None
    ; latent_value = sim_config.initial_mid
    ; pressure = 0.0
    ; last_published_bbo = None
    ; fills_rev = []
    ; fills_by_seq = Hashtbl.create (module Int)
    ; next_fill_seq = 1
    ; equity_samples_rev = []
    ; orders_submitted = 0
    ; orders_rejected_post_only = 0
    ; cancels_confirmed = 0
    ; total_fee_cents = 0.0
    ; filled_shares = 0
    ; buy_shares = 0
    ; sell_shares = 0
    ; traded_notional_cents = 0.0
    ; peak_long = 0
    ; peak_short = 0
    ; markout_quantity = 0
    ; markout_weighted_ticks = 0.0
    }
  in
  refresh_background_quotes sim ~now:start_time;
  publish_feed sim ~now:start_time ~trade:None ~force:true;
  schedule
    sim
    ~at:(Time_ns.add start_time sim_config.refresh_interval)
    Refresh_external;
  let first_trade_delay =
    Time_ns.Span.of_sec
      (Rng.exponential
         sim.rng
         ~mean:(Time_ns.Span.to_sec sim_config.mean_trade_interval))
  in
  schedule sim ~at:(Time_ns.add start_time first_trade_delay) External_market;
  schedule sim ~at:(Time_ns.add start_time sim_config.sample_interval) Sample;
  sim
;;

(** Advance simulated time, processing every event with timestamp <= [target]. *)
let run_until sim target =
  let rec loop () =
    match Event_map.min_binding_opt sim.events with
    | None ->
      if Time_ns.(target > sim.now) then sim.now <- target
    | Some ((event_time, _) as key, event) ->
      if Time_ns.(event_time > target)
      then (
        if Time_ns.(target > sim.now) then sim.now <- target)
      else (
        sim.events <- Event_map.remove key sim.events;
        sim.now <- event_time;
        handle_event sim ~now:event_time event;
        loop ())
  in
  loop ()
;;

(** Mark-to-market result.  The final mark uses the simulated market's current
    external mid, not the strategy's last (possibly stale) feed view. *)
let summary sim : Metrics.t =
  let final_equity_cents = current_equity_cents sim in
  let net_pnl_dollars = final_equity_cents /. 100.0 in
  let fees_paid_dollars = sim.total_fee_cents /. 100.0 in
  let gross_pnl_dollars = net_pnl_dollars +. fees_paid_dollars in
  let traded_notional_dollars = sim.traded_notional_cents /. 100.0 in
  let equity_samples =
    List.rev sim.equity_samples_rev @ [ sim.now, net_pnl_dollars ]
  in
  let avg_markout_ticks =
    if Int.(sim.markout_quantity > 0)
    then Some (sim.markout_weighted_ticks /. Float.of_int sim.markout_quantity)
    else None
  in
  let markout_fill_fraction =
    if Int.(sim.filled_shares > 0)
    then Float.of_int sim.markout_quantity /. Float.of_int sim.filled_shares
    else 0.0
  in
  let cfg = sim.sim_config in
  { Metrics.seed = cfg.seed
  ; duration_sec = Time_ns.Span.to_sec (Time_ns.diff sim.now sim.start_time)
  ; feed_latency_ms = Time_ns.Span.to_ms cfg.feed_latency
  ; order_latency_ms = Time_ns.Span.to_ms cfg.order_latency
  ; reaction_latency_ms = Time_ns.Span.to_ms (Config.reaction_latency cfg)
  ; capital_dollars = sim.capital_dollars
  ; net_pnl_dollars
  ; gross_pnl_dollars
  ; fees_paid_dollars
  ; return_on_capital_pct =
      Metrics.return_on_capital_pct
        ~net_pnl_dollars
        ~capital_dollars:sim.capital_dollars
  ; traded_notional_dollars
  ; edge_bps =
      Metrics.edge_bps ~net_pnl_dollars ~traded_notional_dollars
  ; fill_count = List.length sim.fills_rev
  ; filled_shares = sim.filled_shares
  ; buy_shares = sim.buy_shares
  ; sell_shares = sim.sell_shares
  ; orders_submitted = sim.orders_submitted
  ; orders_rejected_post_only = sim.orders_rejected_post_only
  ; cancels_confirmed = sim.cancels_confirmed
  ; risk_rejections = Strategy.risk_rejections sim.strategy
  ; final_position = Strategy.position sim.strategy
  ; peak_long = sim.peak_long
  ; peak_short = sim.peak_short
  ; max_drawdown_dollars = Metrics.max_drawdown_dollars equity_samples
  ; avg_markout_ticks
  ; markout_fill_fraction
  ; kill_reason = Strategy.kill_reason sim.strategy
  }
;;

let fills sim = List.rev sim.fills_rev
let latency_ms sim = Time_ns.Span.to_ms (Config.reaction_latency sim.sim_config)
let position sim = Strategy.position sim.strategy
let fill_count sim = List.length sim.fills_rev

(* ------------------------------------------------------------------ *)
(* Tests                                                              *)
(* ------------------------------------------------------------------ *)

let test_strategy_config = { Strategy.Config.default with base_quote_size = 50 }
let test_risk_config = { Risk.Config.default with max_loss_dollars = 100.0 }
let test_sim_config = { Config.default with duration = Time_ns.Span.of_sec 2.0 }

let run_for_test sim_config =
  let sim = create sim_config test_strategy_config test_risk_config ~capital_dollars:100_000.0 in
  run_until sim (Time_ns.add sim.start_time sim_config.duration);
  sim, summary sim
;;

let%test_unit "a short simulation produces trades without tripping the kill switch" =
  let _, metrics = run_for_test { test_sim_config with seed = 7 } in
  assert (Int.(metrics.fill_count > 0));
  assert (Int.(metrics.filled_shares > 0));
  assert (Option.is_none metrics.kill_reason);
  assert (Float.is_finite metrics.net_pnl_dollars)
;;

let%test_unit "stopping and resuming at arbitrary times is identical to one run" =
  let config = { test_sim_config with seed = 11 } in
  let sim_full = create config test_strategy_config test_risk_config ~capital_dollars:100_000.0 in
  run_until sim_full (Time_ns.add sim_full.start_time config.duration);
  let sim_chunked = create config test_strategy_config test_risk_config ~capital_dollars:100_000.0 in
  let end_time = Time_ns.add sim_chunked.start_time config.duration in
  let chunk = Time_ns.Span.of_sec 0.137 in
  let rec step t =
    if Time_ns.(t >= end_time)
    then run_until sim_chunked end_time
    else (
      run_until sim_chunked t;
      step (Time_ns.add t chunk))
  in
  step (Time_ns.add sim_chunked.start_time chunk);
  [%test_eq: Sexp.t]
    (Metrics.sexp_of_t (summary sim_full))
    (Metrics.sexp_of_t (summary sim_chunked))
;;
