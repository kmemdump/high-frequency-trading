open! Core
open Types

(** Pre-trade and kill-switch risk controls.

    The checks are deliberately simple and deterministic: an HFT risk layer must
    be fast, auditable, and impossible to bypass from strategy code.  Strategy
    logic calls [check_order] for every new order and [check_loss] whenever it
    marks PnL; cancellation is always allowed, including after a kill. *)
module Config = struct
  type t =
    { max_position_shares : int
    ; max_order_size : int
    ; max_open_order_shares : int
    ; max_price_deviation_ticks : int
    ; max_loss_dollars : float
    ; max_messages_per_sec : int
    ; max_stale_feed : Time_ns.Span.t
    }
  [@@deriving sexp]

  let default =
    { max_position_shares = 600
    ; max_order_size = 200
    ; max_open_order_shares = 1_000
    ; max_price_deviation_ticks = 25
    ; max_loss_dollars = 250.0
    ; max_messages_per_sec = 5_000
    ; max_stale_feed = Time_ns.Span.of_sec 0.25
    }
  ;;

  let validate c =
    if Int.(c.max_position_shares <= 0) then invalid_arg "Risk.Config: max_position_shares <= 0";
    if Int.(c.max_order_size <= 0) then invalid_arg "Risk.Config: max_order_size <= 0";
    if Int.(c.max_open_order_shares <= 0) then invalid_arg "Risk.Config: max_open_order_shares <= 0";
    if Int.(c.max_price_deviation_ticks <= 0)
    then invalid_arg "Risk.Config: max_price_deviation_ticks <= 0";
    if not (Float.(c.max_loss_dollars > 0.0))
    then invalid_arg "Risk.Config: max_loss_dollars <= 0";
    if Int.(c.max_messages_per_sec <= 0)
    then invalid_arg "Risk.Config: max_messages_per_sec <= 0";
    if not (Time_ns.Span.(c.max_stale_feed > zero))
    then invalid_arg "Risk.Config: max_stale_feed <= 0"
  ;;
end

type rejection =
  | Killed of string
  | Invalid_size
  | Invalid_price
  | Stale_feed
  | Price_band
  | Position_limit
  | Open_order_limit
  | Message_rate_limit
[@@deriving sexp, compare, equal]

let rejection_to_string = function
  | Killed reason -> sprintf "kill switch (%s)" reason
  | Invalid_size -> "invalid order size"
  | Invalid_price -> "invalid price"
  | Stale_feed -> "stale market data"
  | Price_band -> "price outside allowed band"
  | Position_limit -> "position limit"
  | Open_order_limit -> "open order limit"
  | Message_rate_limit -> "message rate limit"
;;

type t =
  { config : Config.t
  ; mutable kill_reason : string option
  ; message_times : Time_ns.t Queue.t
  }

let create config = { config; kill_reason = None; message_times = Queue.create () }

let is_killed t = Option.is_some t.kill_reason
let kill_reason t = t.kill_reason

let kill_switch t reason =
  match t.kill_reason with
  | Some _ -> ()
  | None -> t.kill_reason <- Some reason
;;

let one_second = Time_ns.Span.of_int_sec 1

let evict_old t ~now =
  let rec loop () =
    match Queue.peek t.message_times with
    | None -> ()
    | Some oldest ->
      if Time_ns.Span.(Time_ns.diff now oldest >= one_second)
      then (
        ignore (Queue.dequeue t.message_times : Time_ns.t option);
        loop ())
  in
  loop ()
;;

(** Record a message sent to the exchange (new order or cancel). *)
let record_message t ~now =
  evict_old t ~now;
  Queue.enqueue t.message_times now
;;

let messages_in_window t = Queue.length t.message_times

(** Standard worst-case exposure check: assume every buy order fills and no
    sell order fills for the upper bound, and vice versa for the lower bound.
    [open_buy_shares]/[open_sell_shares] are the resting quantities of *other*
    live orders. *)
let check_order
  t
  ~now
  ~(side : Side.t)
  ~price
  ~size
  ~position
  ~open_buy_shares
  ~open_sell_shares
  ~reference_mid
  ~last_feed_time
  =
  match t.kill_reason with
  | Some reason -> Error (Killed reason)
  | None ->
    evict_old t ~now;
    let cfg = t.config in
    if Int.(size <= 0 || size > cfg.max_order_size)
    then Error Invalid_size
    else if Int.(price <= 0)
    then Error Invalid_price
    else if Time_ns.Span.(Time_ns.diff now last_feed_time > cfg.max_stale_feed)
    then Error Stale_feed
    else if Float.(
              abs (Float.of_int price -. reference_mid)
              > Float.of_int cfg.max_price_deviation_ticks)
    then Error Price_band
    else (
      let buy_shares =
        open_buy_shares + (if Side.equal side Side.Buy then size else 0)
      in
      let sell_shares =
        open_sell_shares + if Side.equal side Side.Sell then size else 0
      in
      if Int.(position + buy_shares > cfg.max_position_shares)
      then Error Position_limit
      else if Int.(position - sell_shares < -cfg.max_position_shares)
      then Error Position_limit
      else if Int.(
                open_buy_shares + open_sell_shares + size > cfg.max_open_order_shares)
      then Error Open_order_limit
      else if Int.(messages_in_window t >= cfg.max_messages_per_sec)
      then Error Message_rate_limit
      else Ok ())
;;

(** Update the session kill switch from mark-to-market PnL.  Returns [true] if
    this call tripped the switch. *)
let check_loss t ~pnl_dollars =
  match t.kill_reason with
  | Some _ -> false
  | None ->
    let limit = -.t.config.max_loss_dollars in
    if Float.(pnl_dollars <= limit)
    then (
      kill_switch
        t
        (sprintf
           "loss limit breached: PnL %.2f <= -%.2f"
           pnl_dollars
           t.config.max_loss_dollars);
      true)
    else false
;;

(* ------------------------------------------------------------------ *)
(* Tests                                                              *)
(* ------------------------------------------------------------------ *)

let%test_unit "position and open-order limits are enforced" =
  let t = create Config.default in
  let now = Time_ns.epoch in
  let check ?(position = 0) ?(open_buy = 0) ?(open_sell = 0) ~side ~size () =
    check_order
      t
      ~now
      ~side
      ~price:10_000
      ~size
      ~position
      ~open_buy_shares:open_buy
      ~open_sell_shares:open_sell
      ~reference_mid:10_000.0
      ~last_feed_time:now
  in
  [%test_eq: (unit, rejection) result] (check ~side:Buy ~size:100 ()) (Ok ());
  [%test_eq: (unit, rejection) result]
    (check ~position:550 ~side:Buy ~size:100 ())
    (Error Position_limit);
  [%test_eq: (unit, rejection) result]
    (check ~position:550 ~side:Buy ~size:50 ())
    (Ok ());
  [%test_eq: (unit, rejection) result]
    (check ~position:(-550) ~side:Sell ~size:100 ())
    (Error Position_limit);
  [%test_eq: (unit, rejection) result]
    (check ~position:0 ~open_buy:400 ~open_sell:450 ~side:Buy ~size:200 ())
    (Error Open_order_limit);
  [%test_eq: (unit, rejection) result]
    (check ~position:0 ~side:Buy ~size:201 ())
    (Error Invalid_size)
;;

let%test_unit "stale data, price band, and rate limits reject orders" =
  let t = create { Config.default with max_messages_per_sec = 2 } in
  let now = Time_ns.epoch in
  let later = Time_ns.add now (Time_ns.Span.of_sec 1.0) in
  let check ~at ~price ~last_feed_time =
    check_order
      t
      ~now:at
      ~side:Buy
      ~price
      ~size:10
      ~position:0
      ~open_buy_shares:0
      ~open_sell_shares:0
      ~reference_mid:10_000.0
      ~last_feed_time
  in
  [%test_eq: (unit, rejection) result] (check ~at:now ~price:10_000 ~last_feed_time:now) (Ok ());
  [%test_eq: (unit, rejection) result]
    (check ~at:now ~price:10_000 ~last_feed_time:(Time_ns.add now (Time_ns.Span.of_sec (-1.0))))
    (Error Stale_feed);
  [%test_eq: (unit, rejection) result]
    (check ~at:now ~price:10_100 ~last_feed_time:now)
    (Error Price_band);
  record_message t ~now;
  record_message t ~now;
  [%test_eq: (unit, rejection) result]
    (check ~at:now ~price:10_000 ~last_feed_time:now)
    (Error Message_rate_limit);
  (* One second later the old messages have expired. *)
  [%test_eq: (unit, rejection) result] (check ~at:later ~price:10_000 ~last_feed_time:later) (Ok ())
;;

let%test_unit "loss limit trips the kill switch and blocks new orders" =
  let t = create { Config.default with max_loss_dollars = 250.0 } in
  let now = Time_ns.epoch in
  assert (not (check_loss t ~pnl_dollars:(-100.0)));
  assert (not (is_killed t));
  assert (check_loss t ~pnl_dollars:(-250.0));
  assert (is_killed t);
  assert (not (check_loss t ~pnl_dollars:(-500.0)));
  match
    check_order
      t
      ~now
      ~side:Buy
      ~price:10_000
      ~size:10
      ~position:0
      ~open_buy_shares:0
      ~open_sell_shares:0
      ~reference_mid:10_000.0
      ~last_feed_time:now
  with
  | Error (Killed _) -> ()
  | _ -> failwith "expected Killed rejection"
;;
