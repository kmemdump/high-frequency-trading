open! Core

(** Core domain vocabulary.

    Prices are integer ticks; for this simulator one tick is one US cent, so
    [$100.00] is represented as [10000].  Quantities are integer shares.  Using
    integers on the hot path avoids floating-point rounding differences between
    the matching engine and the PnL ledger. *)

module Side = struct
  type t =
    | Buy
    | Sell
  [@@deriving sexp, compare, equal, hash, enumerate]

  let sign = function
    | Buy -> 1
    | Sell -> -1
  ;;

  let contra = function
    | Buy -> Sell
    | Sell -> Buy
  ;;

  let to_string = function
    | Buy -> "BUY"
    | Sell -> "SELL"
  ;;
end

module Owner = struct
  (* [External] covers both the background liquidity provider and aggressive
     external traders.  [Ours] is the strategy under test. *)
  type t =
    | External
    | Ours
  [@@deriving sexp, compare, equal, hash]

  let to_string = function
    | External -> "external"
    | Ours -> "strategy"
  ;;
end

module Liquidity = struct
  type t =
    | Maker
    | Taker
  [@@deriving sexp, compare, equal, hash]

  let to_string = function
    | Maker -> "maker"
    | Taker -> "taker"
  ;;
end

module Bbo = struct
  type t =
    { bid_price : int
    ; bid_size : int
    ; ask_price : int
    ; ask_size : int
    }
  [@@deriving sexp, compare, equal, hash]

  let mid t =
    (Float.of_int t.bid_price +. Float.of_int t.ask_price) /. 2.0
  ;;

  (** Size-weighted mid: the side showing more liquidity gets more weight. *)
  let microprice t =
    let total = t.bid_size + t.ask_size in
    if total <= 0
    then mid t
    else (
      let bp = Float.of_int t.bid_price in
      let ap = Float.of_int t.ask_price in
      let bs = Float.of_int t.bid_size in
      let as_ = Float.of_int t.ask_size in
      ((bp *. as_) +. (ap *. bs)) /. Float.of_int total)
  ;;

  let spread_ticks t = t.ask_price - t.bid_price

  let to_string t =
    sprintf "bid %d x %d / ask %d x %d" t.bid_price t.bid_size t.ask_price t.ask_size
  ;;
end

module Trade = struct
  type t =
    { price : int
    ; size : int
    ; aggressor : Side.t
    }
  [@@deriving sexp, compare, equal]
end

module Feed_update = struct
  type t =
    { bbo : Bbo.t
    ; trade : Trade.t option
    }
  [@@deriving sexp, compare, equal]
end

(** A fill notification delivered to the strategy. *)
module Execution = struct
  type t =
    { client_id : int
    ; side : Side.t
    ; price : int
    ; qty : int
    ; liquidity : Liquidity.t
    }
  [@@deriving sexp, compare, equal]
end

let cents_to_dollars cents = Float.of_int cents /. 100.0
let dollars_to_cents dollars = Int.of_float (Float.round (dollars *. 100.0))
let format_dollars x = sprintf "$%.2f" x

let format_signed_dollars x =
  if Float.(x < 0.0) then sprintf "-$%.2f" (Float.abs x) else sprintf "+$%.2f" x
;;
