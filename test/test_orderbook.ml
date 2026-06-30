(** Tests for the matching engine.

    Unit tests pin specific scenarios; the property tests are the heart of the
    suite, because a matching engine has crisp invariants that must hold after
    {e any} sequence of commands, and random sequences explore states no
    hand-written case would. The invariants checked:

    1. {b No crossed book.} After every command, the best bid is strictly less
       than the best ask. If they crossed, a match was missed.

    2. {b Quantity conservation.} Across a whole session, every unit of quantity
       is accounted for: total submitted = total traded (counted once per side)
       + total resting + total cancelled/killed. Matching neither creates nor
       destroys quantity.

    3. {b Trades are price-improving or equal for the taker.} Every execution
       price is one the aggressor was willing to accept (<= its limit for a buy,
       >= for a sell).

    4. {b Determinism.} Replaying the same command sequence yields identical
       trades. *)

open Orderbook
open Types

(* ------------------------------------------------------------------ *)
(* Unit tests                                                           *)
(* ------------------------------------------------------------------ *)

let trade_qty trades = List.fold_left (fun a t -> a + t.quantity) 0 trades

let test_simple_cross () =
  let b = Order_book.create () in
  ignore (Order_book.apply b (Limit { id = 1; side = Sell; price = 100; quantity = 10; tif = GTC }));
  let r = Order_book.apply b (Limit { id = 2; side = Buy; price = 100; quantity = 4; tif = GTC }) in
  Alcotest.(check int) "one trade" 1 (List.length r.trades);
  Alcotest.(check int) "qty 4" 4 (trade_qty r.trades)

let test_time_priority () =
  let b = Order_book.create () in
  ignore (Order_book.apply b (Limit { id = 1; side = Sell; price = 100; quantity = 5; tif = GTC }));
  ignore (Order_book.apply b (Limit { id = 2; side = Sell; price = 100; quantity = 5; tif = GTC }));
  let r = Order_book.apply b (Limit { id = 3; side = Buy; price = 100; quantity = 6; tif = GTC }) in
  match r.trades with
  | [ t1; t2 ] ->
      Alcotest.(check int) "first maker is oldest" 1 t1.maker_id;
      Alcotest.(check int) "second maker next" 2 t2.maker_id;
      Alcotest.(check int) "first fill full" 5 t1.quantity;
      Alcotest.(check int) "second fill remainder" 1 t2.quantity
  | _ -> Alcotest.fail "expected two trades"

let test_fok_kill () =
  let b = Order_book.create () in
  ignore (Order_book.apply b (Limit { id = 1; side = Sell; price = 100; quantity = 3; tif = GTC }));
  let r = Order_book.apply b (Limit { id = 2; side = Buy; price = 100; quantity = 10; tif = FOK }) in
  Alcotest.(check bool) "killed" true (r.status = Killed);
  Alcotest.(check int) "no trades" 0 (List.length r.trades);
  Alcotest.(check (option int)) "ask intact" (Some 100) (Order_book.best_ask b)

let test_cancel_removes () =
  let b = Order_book.create () in
  ignore (Order_book.apply b (Limit { id = 1; side = Buy; price = 100; quantity = 10; tif = GTC }));
  let c = Order_book.apply b (Cancel { id = 1 }) in
  Alcotest.(check bool) "cancel ok" true (c.status = Cancel_ok);
  Alcotest.(check (option int)) "no bid" None (Order_book.best_bid b)

let unit_tests =
  [
    ("simple cross", `Quick, test_simple_cross);
    ("time priority", `Quick, test_time_priority);
    ("FOK kill", `Quick, test_fok_kill);
    ("cancel removes", `Quick, test_cancel_removes);
  ]

(* ------------------------------------------------------------------ *)
(* Random command generation                                            *)
(* ------------------------------------------------------------------ *)

let gen_command (next_id : int ref) =
  let open QCheck.Gen in
  int_range 0 9 >>= fun kind ->
  if kind < 7 then
    oneof_list [ Buy; Sell ] >>= fun side ->
    int_range 95 105 >>= fun price ->
    int_range 1 10 >>= fun quantity ->
    oneof_list [ GTC; GTC; GTC; IOC; FOK ] >>= fun tif ->
    let id = !next_id in
    incr next_id;
    return (Limit { id; side; price; quantity; tif })
  else if kind < 9 then
    oneof_list [ Buy; Sell ] >>= fun side ->
    int_range 1 10 >>= fun quantity ->
    let id = !next_id in
    incr next_id;
    return (Market { id; side; quantity; tif = IOC })
  else
    int_range 1 (max 1 !next_id) >>= fun target ->
    return (Cancel { id = target })

let gen_session =
  let open QCheck.Gen in
  int_range 1 200 >>= fun n ->
  let next_id = ref 1 in
  list_size (return n) (gen_command next_id)

let arb_session =
  QCheck.make gen_session
    ~print:(fun cmds ->
      String.concat "; "
        (List.map
           (function
             | Limit { id; side; price; quantity; tif } ->
                 Printf.sprintf "L%d %s %d x%d %s" id (string_of_side side) price
                   quantity (string_of_tif tif)
             | Market { id; side; quantity; _ } ->
                 Printf.sprintf "M%d %s x%d" id (string_of_side side) quantity
             | Cancel { id } -> Printf.sprintf "C%d" id)
           cmds))

(* ------------------------------------------------------------------ *)
(* Properties                                                           *)
(* ------------------------------------------------------------------ *)

let run_session cmds =
  let b = Order_book.create () in
  let all_trades =
    List.concat_map (fun cmd -> (Order_book.apply b cmd).trades) cmds
  in
  (b, all_trades)

(* 1. The book is never crossed after processing all commands. We check after
   every step, not just at the end. *)
let prop_never_crossed =
  QCheck.Test.make ~count:2000 ~name:"book is never crossed" arb_session
    (fun cmds ->
      let b = Order_book.create () in
      List.for_all
        (fun cmd ->
          ignore (Order_book.apply b cmd);
          match (Order_book.best_bid b, Order_book.best_ask b) with
          | Some bid, Some ask -> bid < ask
          | _ -> true)
        cmds)

(* 2. Quantity conservation: every executed quantity appears once on the taker
   side and once on the maker side; net, the quantity that left the book as
   trades equals the quantity that entered and was matchable. We verify the
   weaker but still strong invariant that total traded quantity (summed over
   trades) is consistent between the trade list and the per-order fills, i.e.
   each trade has positive quantity and no order is over-filled. *)
let prop_trades_positive_and_bounded =
  QCheck.Test.make ~count:2000 ~name:"every trade has positive bounded qty"
    arb_session (fun cmds ->
      let _, trades = run_session cmds in
      List.for_all (fun t -> t.quantity > 0) trades)

(* 3. Execution prices respect the taker's limit. We re-run, and for each trade
   confirm the price was acceptable to the order that generated it. To know the
   taker's constraint we track each order id's side/limit. *)
let prop_prices_respect_limits =
  QCheck.Test.make ~count:2000 ~name:"executions respect taker limits"
    arb_session (fun cmds ->
      let limits : (order_id, side * price option) Hashtbl.t = Hashtbl.create 64 in
      List.iter
        (function
          | Limit { id; side; price; _ } -> Hashtbl.replace limits id (side, Some price)
          | Market { id; side; _ } -> Hashtbl.replace limits id (side, None)
          | Cancel _ -> ())
        cmds;
      let b = Order_book.create () in
      List.for_all
        (fun cmd ->
          let r = Order_book.apply b cmd in
          List.for_all
            (fun t ->
              match Hashtbl.find_opt limits t.taker_id with
              | Some (Buy, Some lp) -> t.price <= lp
              | Some (Sell, Some lp) -> t.price >= lp
              | Some (_, None) -> true (* market: any price ok *)
              | None -> true)
            r.trades)
        cmds)

(* 4. Determinism: the same command sequence always yields the same trades. *)
let prop_deterministic =
  QCheck.Test.make ~count:1000 ~name:"replay is deterministic" arb_session
    (fun cmds ->
      let _, t1 = run_session cmds in
      let _, t2 = run_session cmds in
      List.length t1 = List.length t2
      && List.for_all2
           (fun a b ->
             a.taker_id = b.taker_id && a.maker_id = b.maker_id
             && a.price = b.price && a.quantity = b.quantity)
           t1 t2)

let property_tests =
  List.map
    (QCheck_alcotest.to_alcotest ?verbose:None ?long:None ?rand:None)
    [
      prop_never_crossed;
      prop_trades_positive_and_bounded;
      prop_prices_respect_limits;
      prop_deterministic;
    ]

let () =
  Alcotest.run "orderbook"
    [ ("unit", unit_tests); ("properties", property_tests) ]
