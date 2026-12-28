open! Core

(** Parameters for the synthetic market and the discrete-event simulator.

    All durations are [Time_ns.Span.t]; simulation time starts at [Time_ns.epoch]. *)
type t =
  { seed : int
  ; duration : Time_ns.Span.t
  ; refresh_interval : Time_ns.Span.t
  ; mean_trade_interval : Time_ns.Span.t
  ; feed_latency : Time_ns.Span.t
  ; order_latency : Time_ns.Span.t
  ; markout_horizon : Time_ns.Span.t
  ; sample_interval : Time_ns.Span.t
  ; initial_mid : float
  ; background_levels : int
  ; background_half_spread_ticks : int
  ; background_base_size : int
  ; background_depth_size_step : float
  ; background_size_skew : float
  ; background_repricing_band : float
  ; pressure_rho : float
  ; pressure_sigma : float
  ; pressure_clip : float
  ; value_drift_per_refresh : float
  ; value_noise_ticks : float
  ; flow_trade_bias : float
  ; trade_size_min : int
  ; trade_size_max : int
  ; trade_size_exponent : float
  }
[@@deriving sexp]

let default =
  { seed = 42
  ; duration = Time_ns.Span.of_sec 60.0
  ; refresh_interval = Time_ns.Span.of_sec 0.005
  ; mean_trade_interval = Time_ns.Span.of_sec 0.050
  ; feed_latency = Time_ns.Span.of_sec 0.0002
  ; order_latency = Time_ns.Span.of_sec 0.0003
  ; markout_horizon = Time_ns.Span.of_sec 0.100
  ; sample_interval = Time_ns.Span.of_sec 0.100
  ; initial_mid = 10_000.0
  ; background_levels = 5
  ; background_half_spread_ticks = 1
  ; background_base_size = 600
  ; background_depth_size_step = 0.15
  ; background_size_skew = 0.45
  ; background_repricing_band = 0.75
  ; pressure_rho = 0.97
  ; pressure_sigma = 0.55
  ; pressure_clip = 2.5
  ; value_drift_per_refresh = 0.035
  ; value_noise_ticks = 0.50
  ; flow_trade_bias = 1.2
  ; trade_size_min = 100
  ; trade_size_max = 600
  ; trade_size_exponent = 2.0
  }
;;

let reaction_latency t = Time_ns.Span.(t.feed_latency + t.order_latency)

let validate t =
  let open Time_ns.Span in
  let check_pos name span =
    if not (span > zero) then invalid_argf "Config: %s must be positive" name ()
  in
  check_pos "duration" t.duration;
  check_pos "refresh_interval" t.refresh_interval;
  check_pos "mean_trade_interval" t.mean_trade_interval;
  check_pos "markout_horizon" t.markout_horizon;
  check_pos "sample_interval" t.sample_interval;
  if t.feed_latency < zero then invalid_arg "Config: feed_latency < 0";
  if t.order_latency < zero then invalid_arg "Config: order_latency < 0";
  if Int.(t.background_levels < 1) then invalid_arg "Config: background_levels < 1";
  if Int.(t.background_half_spread_ticks < 1)
  then invalid_arg "Config: background_half_spread_ticks < 1";
  if Int.(t.background_base_size < 1) then invalid_arg "Config: background_base_size < 1";
  if not (Float.(t.pressure_rho >= 0.0 && t.pressure_rho < 1.0))
  then invalid_arg "Config: pressure_rho must be in [0, 1)";
  if Int.(t.trade_size_min < 1 || t.trade_size_max < t.trade_size_min)
  then invalid_arg "Config: invalid trade size range"
;;
