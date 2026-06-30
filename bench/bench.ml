(** Microbenchmarks for the matching engine.

    We measure the operations that dominate a real venue's hot path:

    - {b Insert + rest}: submitting limit orders that do not cross, i.e. pure
      book growth and the cost of finding/creating price levels.
    - {b Match}: submitting aggressors that cross and consume resting liquidity,
      i.e. the matching loop and queue churn.
    - {b Cancel}: the O(1) cancel path, including the id-index lookup and lazy
      flagging.

    A hand-rolled wall-clock timer keeps dependencies minimal; swap in
    [core_bench] for rigorous, noise-controlled statistics (a one-line dune
    change). Numbers are reported as operations per second. *)

open Orderbook
open Types

let now = Unix.gettimeofday

let timed name n (f : unit -> unit) =
  let t0 = now () in
  f ();
  let dt = now () -. t0 in
  let rate = float_of_int n /. dt in
  Printf.printf "%-28s %9d ops %8.3f s %12.0f ops/sec\n" name n dt rate

(* Insert N non-crossing limit orders spread across a band of prices, alternating
   sides far enough apart that nothing matches. *)
let bench_insert n =
  let b = Order_book.create () in
  timed "insert (resting limits)" n (fun () ->
      for i = 1 to n do
        (* bids 1..1000, asks 2001..3000: never cross *)
        let side, price =
          if i land 1 = 0 then (Buy, 1000 - (i mod 1000))
          else (Sell, 2000 + (i mod 1000))
        in
        ignore
          (Order_book.apply b
             (Limit { id = i; side; price; quantity = 10; tif = GTC }))
      done)

(* Rest N buy orders, then sweep them all with marketable sells, measuring the
   matching loop. *)
let bench_match n =
  let b = Order_book.create () in
  for i = 1 to n do
    ignore
      (Order_book.apply b
         (Limit { id = i; side = Buy; price = 100; quantity = 1; tif = GTC }))
  done;
  timed "match (sweep resting)" n (fun () ->
      (* one big aggressor consuming everything at price 100 *)
      ignore
        (Order_book.apply b
           (Limit { id = n + 1; side = Sell; price = 100; quantity = n; tif = GTC })))

(* Rest N orders then cancel them all, measuring the O(1) cancel path. *)
let bench_cancel n =
  let b = Order_book.create () in
  for i = 1 to n do
    ignore
      (Order_book.apply b
         (Limit { id = i; side = Buy; price = 100 + (i mod 50); quantity = 1; tif = GTC }))
  done;
  timed "cancel (by id)" n (fun () ->
      for i = 1 to n do
        ignore (Order_book.apply b (Cancel { id = i }))
      done)

let () =
  let n = try int_of_string Sys.argv.(1) with _ -> 1_000_000 in
  Printf.printf "Order book microbenchmarks (n = %d)\n" n;
  Printf.printf "%s\n" (String.make 72 '-');
  bench_insert n;
  bench_match n;
  bench_cancel n
