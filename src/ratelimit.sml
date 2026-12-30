(* ratelimit.sml -- pure rate limiters.

   The three policies are unified under one opaque datatype `t`, with a private
   record of state per policy. `allow` dispatches on the policy, computes the
   verdict from the caller-supplied tick, and returns the successor limiter.
   Nothing here reads a clock, performs IO, draws randomness, or uses threads:
   every value is a deterministic function of its inputs, so behaviour is
   byte-identical under MLton and Poly/ML. ASCII '-' is used throughout (never
   the SML negation glyph) and no list-sorting library is needed. *)

structure RateLimit :> RATELIMIT =
struct
  type request = { now : int, cost : int }

  (* Per-policy mutable-free state. `seen` is the most recent tick observed by
     this limiter line (NONE before the first request); an older `now` is read
     as `seen`, so a stale clock never moves the limiter backwards.

       TB: `capacity` whole-token ceiling, continuous `refill` rate, real-valued
           `tokens` left just after the last admitted request, at tick `last`.
       LB: `capacity` ceiling, continuous `leak` rate, real-valued `level`
           (queued units) just after the last admitted request, at tick `last`.
       SW: `limit` per `window` ticks, `index` is the number of the current
           fixed window (tick div window), `cur` / `prev` are the counts in the
           current and immediately-previous windows.

     Refills and leaks are computed from `now - last` in one step. Rejected and
     free requests leave `tokens`/`level` and `last` alone: rewriting them would
     add a rounding error per probe and make verdicts depend on the probing. *)
  datatype t =
      TB of { capacity : int, refill : real, tokens : real, last : int,
              seen : int option }
    | LB of { capacity : int, leak : real, level : real, last : int,
              seen : int option }
    | SW of { limit : int, window : int, index : int, cur : int, prev : int,
              seen : int option }

  type decision = bool * t

  (* Whole units, floored and clamped into [0, cap]. *)
  fun clampFloor (x, cap) =
    let
      val n = Real.floor x
    in
      if n < 0 then 0 else if n > cap then cap else n
    end

  (* Finite and non-negative; written so that NaN is rejected too. *)
  fun validRate r = Real.isFinite r andalso r >= 0.0

  fun tokenBucket { capacity, refillPerTick } =
    if capacity <= 0 orelse not (validRate refillPerTick) then raise Domain
    else TB { capacity = capacity, refill = refillPerTick,
              tokens = Real.fromInt capacity, last = 0, seen = NONE }

  fun leakyBucket { capacity, leakPerTick } =
    if capacity <= 0 orelse not (validRate leakPerTick) then raise Domain
    else LB { capacity = capacity, leak = leakPerTick,
              level = 0.0, last = 0, seen = NONE }

  fun slidingWindow { limit, windowTicks } =
    if limit <= 0 orelse windowTicks <= 0 then raise Domain
    else SW { limit = limit, window = windowTicks,
              index = 0, cur = 0, prev = 0, seen = NONE }

  (* The tick a request is judged at: `now`, or `seen` if `now` is older. *)
  fun clock (NONE, now) = now
    | clock (SOME seen, now) = Int.max (seen, now)

  (* Elapsed ticks since `last`, never negative. The difference of two `int`s
     may not fit an `int`, so it is taken in LargeInt. *)
  fun elapsed (now, last) =
    if now > last then Real.fromLargeInt (Int.toLarge now - Int.toLarge last)
    else 0.0

  (* --- token bucket ----------------------------------------------------- *)

  (* Tokens available after refilling to `now`, capped at capacity. *)
  fun tbRefill (capacity, refill, tokens, last, now) =
    let
      val grown = tokens + refill * elapsed (now, last)
      val cap = Real.fromInt capacity
    in
      if grown > cap then cap else grown
    end

  (* --- leaky bucket ----------------------------------------------------- *)

  (* Level after leaking to `now`, never below empty. *)
  fun lbLeak (leak, level, last, now) =
    let
      val drained = level - leak * elapsed (now, last)
    in
      if drained < 0.0 then 0.0 else drained
    end

  (* --- sliding window --------------------------------------------------- *)

  (* Roll the fixed window forward so that `now` falls inside the current
     window, carrying `cur`/`prev` appropriately, then return the rolled state
     together with the weighted estimate of the load at `now`. `now` comes from
     `clock`, so it is never before the stored window unless nothing has been
     counted yet; floor division makes negative ticks work like any other. *)
  fun swRoll (window, index, cur, prev, now) =
    let
      val index' = now div window
      val (cur', prev') =
        if index' = index then (cur, prev)
        else if index' > index andalso index' - 1 = index then (0, cur)
        else (0, 0)
      val intoWindow = now mod window           (* 0 .. window-1 *)
      val weight =
        Real.fromInt (window - intoWindow) / Real.fromInt window
      val estimate = Real.fromInt prev' * weight + Real.fromInt cur'
    in
      { index = index', cur = cur', prev = prev', estimate = estimate }
    end

  (* --- allow ------------------------------------------------------------ *)

  fun allow lim { now, cost } =
    case lim of
      TB { capacity, refill, tokens, last, seen } =>
        let
          val now = clock (seen, now)
          val avail = tbRefill (capacity, refill, tokens, last, now)
          fun state (tokens, last) =
            TB { capacity = capacity, refill = refill,
                 tokens = tokens, last = last, seen = SOME now }
        in
          if cost <= 0 then (true, state (tokens, last))
          else if Real.fromInt cost <= avail then
            (true, state (avail - Real.fromInt cost, now))
          else (false, state (tokens, last))
        end
    | LB { capacity, leak, level, last, seen } =>
        let
          val now = clock (seen, now)
          val lvl = lbLeak (leak, level, last, now)
          fun state (level, last) =
            LB { capacity = capacity, leak = leak,
                 level = level, last = last, seen = SOME now }
        in
          if cost <= 0 then (true, state (level, last))
          else if lvl + Real.fromInt cost <= Real.fromInt capacity then
            (true, state (lvl + Real.fromInt cost, now))
          else (false, state (level, last))
        end
    | SW { limit, window, index, cur, prev, seen } =>
        let
          val now = clock (seen, now)
          val { index, cur, prev, estimate } =
            swRoll (window, index, cur, prev, now)
          fun state cur =
            SW { limit = limit, window = window, index = index,
                 cur = cur, prev = prev, seen = SOME now }
        in
          if cost <= 0 then (true, state cur)
          else if estimate + Real.fromInt cost <= Real.fromInt limit then
            (true, state (cur + cost))
          else (false, state cur)
        end

  (* --- available -------------------------------------------------------- *)

  fun available lim now =
    case lim of
      TB { capacity, refill, tokens, last, seen } =>
        clampFloor (tbRefill (capacity, refill, tokens, last, clock (seen, now)),
                    capacity)
    | LB { capacity, leak, level, last, seen } =>
        let
          val lvl = lbLeak (leak, level, last, clock (seen, now))
        in
          clampFloor (Real.fromInt capacity - lvl, capacity)
        end
    | SW { limit, window, index, cur, prev, seen } =>
        let
          val { estimate, ... } =
            swRoll (window, index, cur, prev, clock (seen, now))
        in
          clampFloor (Real.fromInt limit - estimate, limit)
        end
end
