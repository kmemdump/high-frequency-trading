open! Core
open Types

(** A price-time-priority limit order book.

    Design notes:
    - Price levels live in ordered maps; each level is a FIFO queue of order ids.
    - Cancellations are lazy tombstones: the id is removed from [orders] but its
      slot in the level queue is discarded when it reaches the front.
    - [external_total] tracks liquidity owned by external participants only.  The
      simulated market-data feed publishes this "reference BBO", which lets the
      strategy compute its signal without its own resting quotes feeding back
      into that signal.  Matching itself always uses the full book. *)

module IntMap = Stdlib.Map.Make (struct
    type t = int

    let compare = Int.compare
  end)

module Level = struct
  type t =
    { queue : int Queue.t
    ; mutable total : int
    ; mutable external_total : int
    }

  let create () = { queue = Queue.create (); total = 0; external_total = 0 }
end

type resting =
  { id : int
  ; side : Side.t
  ; price : int
  ; mutable remaining : int
  ; owner : Owner.t
  }

type fill =
  { maker_id : int
  ; maker_owner : Owner.t
  ; maker_side : Side.t
  ; price : int
  ; qty : int
  }
[@@deriving sexp, compare, equal]

type t =
  { mutable bids : Level.t IntMap.t
  ; mutable asks : Level.t IntMap.t
  ; orders : (int, resting) Hashtbl.t
  }

type submit_result =
  | Post_only_rejected
  | Accepted of
      { fills : fill list
      ; remaining : int
      }

let create () =
  { bids = IntMap.empty
  ; asks = IntMap.empty
  ; orders = Hashtbl.create (module Int)
  }
;;

let level_map t = function
  | Side.Buy -> t.bids
  | Side.Sell -> t.asks
;;

let set_level_map t side map =
  match side with
  | Side.Buy -> t.bids <- map
  | Side.Sell -> t.asks <- map
;;

let find_order t id = Hashtbl.find t.orders id
let mem_order t id = Hashtbl.mem t.orders id
let order_count t = Hashtbl.length t.orders

let remove_level t side price =
  set_level_map t side (IntMap.remove price (level_map t side))
;;

(** Add a resting order without matching.  Callers are responsible for
    enforcing post-only/crossing rules first. *)
let add_resting t ~id ~side ~price ~size ~owner =
  if Int.(size <= 0) then invalid_arg "Book.add_resting: size must be positive";
  if Hashtbl.mem t.orders id then invalid_arg "Book.add_resting: duplicate order id";
  let order = { id; side; price; remaining = size; owner } in
  Hashtbl.set t.orders ~key:id ~data:order;
  let levels = level_map t side in
  let level, is_new =
    match IntMap.find_opt price levels with
    | Some level -> level, false
    | None -> Level.create (), true
  in
  Queue.enqueue level.queue id;
  level.total <- level.total + size;
  if Owner.equal owner Owner.External
  then level.external_total <- level.external_total + size;
  if is_new then set_level_map t side (IntMap.add price level levels)
;;

let best_bid t = Option.map (IntMap.max_binding_opt t.bids) ~f:fst
let best_ask t = Option.map (IntMap.min_binding_opt t.asks) ~f:fst

let best_bid_level t = IntMap.max_binding_opt t.bids
let best_ask_level t = IntMap.min_binding_opt t.asks

let best_opposite_level t taker_side =
  match taker_side with
  | Side.Buy -> best_ask_level t
  | Side.Sell -> best_bid_level t
;;

let book_bbo t =
  match best_bid_level t, best_ask_level t with
  | Some (bp, bl), Some (ap, al) ->
    Some { Bbo.bid_price = bp; bid_size = bl.total; ask_price = ap; ask_size = al.total }
  | _ -> None
;;

let external_bbo t =
  (* Levels are few and the maps are keyed in ascending price order.  Folding
     over bids leaves the highest external bid in the accumulator; folding over
     asks keeps the first (lowest) external ask. *)
  let best_bid =
    IntMap.fold
      (fun price (level : Level.t) acc ->
        if Int.(level.external_total > 0) then Some (price, level) else acc)
      t.bids
      None
  in
  let best_ask =
    IntMap.fold
      (fun price (level : Level.t) acc ->
        match acc with
        | Some _ -> acc
        | None ->
          if Int.(level.external_total > 0) then Some (price, level) else None)
      t.asks
      None
  in
  match best_bid, best_ask with
  | Some (bp, bl), Some (ap, al) ->
    Some
      { Bbo.bid_price = bp
      ; bid_size = bl.external_total
      ; ask_price = ap
      ; ask_size = al.external_total
      }
  | _ -> None
;;

let depth t side price =
  match IntMap.find_opt price (level_map t side) with
  | None -> 0
  | Some level -> level.total
;;

let rec front_active t (level : Level.t) =
  match Queue.peek level.queue with
  | None -> None
  | Some id ->
    (match Hashtbl.find t.orders id with
     | Some order -> Some order
     | None ->
       ignore (Queue.dequeue level.queue : int option);
       front_active t level)
;;

let cancel t id =
  match Hashtbl.find t.orders id with
  | None -> false
  | Some order ->
    Hashtbl.remove t.orders id;
    let levels = level_map t order.side in
    (match IntMap.find_opt order.price levels with
     | None -> ()
     | Some level ->
       level.total <- level.total - order.remaining;
       if Owner.equal order.owner Owner.External
       then level.external_total <- level.external_total - order.remaining;
       if Int.(level.total <= 0) then remove_level t order.side order.price);
    true
;;

let crosses ~taker_side ~limit_price ~resting_price =
  match taker_side, limit_price with
  | _, None -> true
  | Side.Buy, Some limit -> resting_price <= limit
  | Side.Sell, Some limit -> resting_price >= limit
;;

(** Match an incoming order against resting liquidity, with price-time
    priority.  Returns (maker fills in execution order, unfilled quantity).
    The incoming order itself is never rested here. *)
let match_incoming t ~taker_side ~limit_price ~size =
  if Int.(size < 0) then invalid_arg "Book.match_incoming: negative size";
  let remaining = ref size in
  let fills = ref [] in
  let rec consume_level (level : Level.t) =
    if Int.(!remaining > 0)
    then (
      match front_active t level with
      | None -> ()
      | Some maker ->
        let qty = Int.min !remaining maker.remaining in
        maker.remaining <- maker.remaining - qty;
        level.total <- level.total - qty;
        if Owner.equal maker.owner Owner.External
        then level.external_total <- level.external_total - qty;
        fills
        := { maker_id = maker.id
           ; maker_owner = maker.owner
           ; maker_side = maker.side
           ; price = maker.price
           ; qty
           }
           :: !fills;
        remaining := !remaining - qty;
        if Int.(maker.remaining = 0)
        then (
          ignore (Queue.dequeue level.queue : int option);
          Hashtbl.remove t.orders maker.id);
        consume_level level)
  in
  let rec loop () =
    if Int.(!remaining > 0)
    then (
      match best_opposite_level t taker_side with
      | None -> ()
      | Some (price, level) ->
        if crosses ~taker_side ~limit_price ~resting_price:price
        then (
          consume_level level;
          if Int.(level.total <= 0) then remove_level t (Side.contra taker_side) price;
          loop ()))
  in
  loop ();
  List.rev !fills, !remaining
;;

let post_only_would_cross t ~side ~price =
  match side with
  | Side.Buy ->
    (match best_ask t with
     | Some ask -> price >= ask
     | None -> false)
  | Side.Sell ->
    (match best_bid t with
     | Some bid -> price <= bid
     | None -> false)
;;

(** Submit a limit order.  Matching happens first (unless post-only and the
    order would cross), then any remainder rests at [price]. *)
let submit_limit t ~id ~side ~price ~size ~owner ~post_only =
  if Int.(size <= 0) then invalid_arg "Book.submit_limit: size must be positive";
  if post_only && post_only_would_cross t ~side ~price
  then Post_only_rejected
  else (
    let fills, remaining =
      match_incoming t ~taker_side:side ~limit_price:(Some price) ~size
    in
    if Int.(remaining > 0) then add_resting t ~id ~side ~price ~size:remaining ~owner;
    Accepted { fills; remaining })
;;

let total_shares t side =
  IntMap.fold (fun _ (level : Level.t) acc -> acc + level.total) (level_map t side) 0
;;

let total_external_shares t side =
  IntMap.fold
    (fun _ (level : Level.t) acc -> acc + level.external_total)
    (level_map t side)
    0
;;

(* ------------------------------------------------------------------ *)
(* Tests                                                              *)
(* ------------------------------------------------------------------ *)

let%test_unit "price-time priority at a single level" =
  let book = create () in
  add_resting book ~id:1 ~side:Sell ~price:101 ~size:100 ~owner:External;
  add_resting book ~id:2 ~side:Sell ~price:101 ~size:50 ~owner:External;
  let fills, remaining = match_incoming book ~taker_side:Buy ~limit_price:None ~size:120 in
  let summary = List.map fills ~f:(fun f -> f.maker_id, f.qty) in
  [%test_eq: (int * int) list] summary [ 1, 100; 2, 20 ];
  [%test_eq: int] remaining 0;
  [%test_eq: int] (depth book Sell 101) 30;
  [%test_eq: int] (order_count book) 1
;;

let%test_unit "best price is matched before worse prices" =
  let book = create () in
  add_resting book ~id:1 ~side:Sell ~price:102 ~size:100 ~owner:External;
  add_resting book ~id:2 ~side:Sell ~price:101 ~size:40 ~owner:External;
  add_resting book ~id:3 ~side:Sell ~price:101 ~size:60 ~owner:External;
  let fills, remaining = match_incoming book ~taker_side:Buy ~limit_price:(Some 102) ~size:130 in
  let summary = List.map fills ~f:(fun f -> f.maker_id, f.price, f.qty) in
  [%test_eq: (int * int * int) list] summary [ 2, 101, 40; 3, 101, 60; 1, 102, 30 ];
  [%test_eq: int] remaining 0;
  [%test_eq: int option] (best_ask book) (Some 102);
  [%test_eq: int] (depth book Sell 102) 70
;;

let%test_unit "limit price stops the sweep" =
  let book = create () in
  add_resting book ~id:1 ~side:Sell ~price:101 ~size:50 ~owner:External;
  add_resting book ~id:2 ~side:Sell ~price:103 ~size:50 ~owner:External;
  let fills, remaining = match_incoming book ~taker_side:Buy ~limit_price:(Some 102) ~size:100 in
  [%test_eq: int list] (List.map fills ~f:(fun f -> f.qty)) [ 50 ];
  [%test_eq: int] remaining 50;
  [%test_eq: int option] (best_ask book) (Some 103)
;;

let%test_unit "cancel removes liquidity and lazily skips tombstones" =
  let book = create () in
  add_resting book ~id:1 ~side:Buy ~price:99 ~size:100 ~owner:External;
  add_resting book ~id:2 ~side:Buy ~price:99 ~size:100 ~owner:External;
  add_resting book ~id:3 ~side:Buy ~price:99 ~size:100 ~owner:Ours;
  assert (cancel book 1);
  assert (not (cancel book 1));
  [%test_eq: int] (depth book Buy 99) 200;
  let fills, _ = match_incoming book ~taker_side:Sell ~limit_price:None ~size:150 in
  let summary = List.map fills ~f:(fun f -> f.maker_id, f.qty) in
  [%test_eq: (int * int) list] summary [ 2, 100; 3, 50 ];
  [%test_eq: int] (depth book Buy 99) 50;
  [%test_eq: int] (total_shares book Buy) 50;
  [%test_eq: int] (total_external_shares book Buy) 0
;;

let%test_unit "post-only rejects crossing orders and accepts improving orders" =
  let book = create () in
  add_resting book ~id:1 ~side:Buy ~price:99 ~size:100 ~owner:External;
  add_resting book ~id:2 ~side:Sell ~price:101 ~size:100 ~owner:External;
  (* Buying at the ask would cross. *)
  (match submit_limit book ~id:3 ~side:Buy ~price:101 ~size:10 ~owner:Ours ~post_only:true with
   | Post_only_rejected -> ()
   | Accepted _ -> failwith "expected rejection");
  (* Buying inside the spread rests. *)
  (match submit_limit book ~id:4 ~side:Buy ~price:100 ~size:10 ~owner:Ours ~post_only:true with
   | Post_only_rejected -> failwith "expected acceptance"
   | Accepted { fills; remaining } ->
     [%test_eq: int] (List.length fills) 0;
     [%test_eq: int] remaining 10);
  [%test_eq: int option] (best_bid book) (Some 100);
  [%test_eq: int option] (Option.map (external_bbo book) ~f:(fun b -> b.bid_price)) (Some 99);
  [%test_eq: int option] (Option.map (external_bbo book) ~f:(fun b -> b.bid_size)) (Some 100)
;;

let%test_unit "a crossing limit order fills resting strategy orders and rests the remainder" =
  let book = create () in
  add_resting book ~id:1 ~side:Sell ~price:100 ~size:40 ~owner:Ours;
  add_resting book ~id:2 ~side:Sell ~price:100 ~size:60 ~owner:External;
  add_resting book ~id:3 ~side:Buy ~price:99 ~size:100 ~owner:External;
  let result =
    submit_limit book ~id:4 ~side:Buy ~price:100 ~size:70 ~owner:External ~post_only:false
  in
  (match result with
   | Post_only_rejected -> failwith "unexpected rejection"
   | Accepted { fills; remaining } ->
     let summary =
       List.map fills ~f:(fun f ->
         f.maker_id, f.maker_owner, f.qty)
     in
     [%test_eq: (int * Owner.t * int) list]
       summary
       [ 1, Ours, 40; 2, External, 30 ];
     [%test_eq: int] remaining 0);
  [%test_eq: int] (depth book Sell 100) 30;
  [%test_eq: int] (total_shares book Sell) 30
;;

let%test_unit "external_bbo ignores strategy-only price levels" =
  let book = create () in
  add_resting book ~id:1 ~side:Buy ~price:99 ~size:100 ~owner:External;
  add_resting book ~id:2 ~side:Sell ~price:101 ~size:100 ~owner:External;
  add_resting book ~id:3 ~side:Buy ~price:100 ~size:25 ~owner:Ours;
  add_resting book ~id:4 ~side:Sell ~price:100 ~size:25 ~owner:Ours;
  let bbo = Option.value_exn (external_bbo book) in
  [%test_eq: int] bbo.bid_price 99;
  [%test_eq: int] bbo.ask_price 101;
  [%test_eq: int] bbo.bid_size 100;
  [%test_eq: int] bbo.ask_size 100;
  [%test_eq: int] (total_shares book Buy) 125;
  [%test_eq: int] (total_external_shares book Buy) 100
;;
