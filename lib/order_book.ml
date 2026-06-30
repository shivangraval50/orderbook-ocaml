(** The limit order book and its matching engine.

    {1 Data structures and why}

    A matching engine has to answer two questions extremely often:

    - {b "What is the best price on each side, and which order there is next in
      line?"} — asked on every incoming order that might trade.
    - {b "Where is order [id] so I can cancel it?"} — asked on every cancel.

    The classic design, implemented here, uses three structures working
    together:

    1. {b Two price-indexed maps}, one per side ([bids], [asks]), mapping a
       [price] to the queue of orders resting at that price. Bids are searched
       from the highest price down, asks from the lowest price up. We use OCaml's
       balanced-tree {!Stdlib.Map}, giving O(log L) access to a level (L = number
       of distinct price levels) and, crucially, O(log L) access to the {e best}
       level via [Map.max_binding] / [Map.min_binding]. A production engine often
       replaces this with an array indexed by tick for O(1) best-price access
       when the price range is bounded; that tradeoff is discussed in the README.

    2. {b A FIFO queue per price level} ({!Stdlib.Queue}), preserving time
       priority: the order that arrived first at a given price is matched first.
       Enqueue and dequeue are O(1).

    3. {b An order-id index} ({!Stdlib.Hashtbl}) mapping each live order's id to
       the very same mutable {!Types.resting_order} record sitting in a queue.
       This makes cancellation O(1): look up the record and flag it. We do {e
       lazy deletion} — a cancelled order is flagged, not spliced out of the
       queue (splicing a node out of the middle of a FIFO queue is O(n)).
       Flagged orders are skipped and discarded when they reach the front during
       matching. This keeps both cancel and match on their fast paths.

    {1 Matching}

    An incoming aggressor walks the opposite side from best price inward,
    consuming resting quantity until it is exhausted or the prices no longer
    cross. Each consumed slice produces a {!Types.trade} at the resting order's
    price (passive side sets the price). Whatever remains of a limit GTC order is
    then rested; IOC/market remainders are cancelled; FOK is checked up front. *)

open Types

(** Bids: we want the highest price first. Asks: the lowest price first. Both
    are [int]-keyed maps; we choose the extreme binding per side. Using a single
    ascending [Int] map for both and reading from opposite ends keeps the code
    uniform and avoids a custom reverse comparator. *)
module Price_map = Map.Make (Int)

type level = {
  price : price;
  orders : resting_order Queue.t;  (** FIFO; front = oldest = highest priority *)
  mutable total : quantity;  (** sum of live quantity, for O(1) depth queries *)
}

type t = {
  mutable bids : level Price_map.t;
  mutable asks : level Price_map.t;
  index : (order_id, resting_order) Hashtbl.t;  (** id -> the live record *)
  mutable last_trade_price : price option;
}

let create () : t =
  {
    bids = Price_map.empty;
    asks = Price_map.empty;
    index = Hashtbl.create 1024;
    last_trade_price = None;
  }

let book_for (t : t) (side : side) : level Price_map.t =
  match side with Buy -> t.bids | Sell -> t.asks

let set_book (t : t) (side : side) (m : level Price_map.t) : unit =
  match side with Buy -> t.bids <- m | Sell -> t.asks <- m

(* ------------------------------------------------------------------ *)
(* Best-price access                                                    *)
(* ------------------------------------------------------------------ *)

(** Best bid = highest bid price = max binding of the bids map. Best ask =
    lowest ask price = min binding of the asks map. Returns the price level or
    [None] if that side is empty. *)
let rec best_level (t : t) (side : side) : level option =
  let m = book_for t side in
  if Price_map.is_empty m then None
  else
    let price, lvl =
      match side with
      | Buy -> Price_map.max_binding m
      | Sell -> Price_map.min_binding m
    in
    if lvl.total > 0 then Some lvl
    else begin
      (* Stale empty level (all orders cancelled/filled): drop it from the map
         and look again. This keeps top-of-book honest under lazy deletion and
         opportunistically garbage-collects dead levels. *)
      set_book t side (Price_map.remove price m);
      best_level t side
    end

let best_price (t : t) (side : side) : price option =
  Option.map (fun lvl -> lvl.price) (best_level t side)

(** Best bid and best ask together — the top of book. *)
let best_bid (t : t) : price option = best_price t Buy
let best_ask (t : t) : price option = best_price t Sell

(* ------------------------------------------------------------------ *)
(* Resting an order                                                     *)
(* ------------------------------------------------------------------ *)

(** Append [ro] to the back of its price level (creating the level if needed)
    and register it in the id index. Back of the queue = newest = lowest time
    priority, which is exactly right. *)
let rest_order (t : t) (ro : resting_order) : unit =
  let m = book_for t ro.side in
  let level =
    match Price_map.find_opt ro.price m with
    | Some lvl -> lvl
    | None ->
        let lvl = { price = ro.price; orders = Queue.create (); total = 0 } in
        set_book t ro.side (Price_map.add ro.price lvl m);
        lvl
  in
  Queue.push ro level.orders;
  level.total <- level.total + ro.quantity;
  Hashtbl.replace t.index ro.id ro

(** Drop the front of a level's queue while it is a dead (cancelled or
    zero-quantity) order, so the front is always a live order or the queue is
    empty. Also removes the level entirely once empty. *)
let rec clean_front (t : t) (side : side) (lvl : level) : unit =
  match Queue.peek_opt lvl.orders with
  | Some ro when ro.cancelled || ro.quantity <= 0 ->
      ignore (Queue.pop lvl.orders);
      Hashtbl.remove t.index ro.id;
      clean_front t side lvl
  | Some _ -> ()
  | None ->
      (* level emptied: remove it from the side map *)
      set_book t side (Price_map.remove lvl.price (book_for t side))

(* ------------------------------------------------------------------ *)
(* Price crossing test                                                  *)
(* ------------------------------------------------------------------ *)

(** Does an aggressor on [side] at [limit_price] cross a resting order on the
    opposite side priced at [resting_price]? A buyer crosses asks at or below
    its limit; a seller crosses bids at or above its limit. Market orders pass
    [None] for the limit and always cross. *)
let crosses (side : side) (limit_price : price option) (resting_price : price) :
    bool =
  match (side, limit_price) with
  | _, None -> true
  | Buy, Some lp -> resting_price <= lp
  | Sell, Some lp -> resting_price >= lp

(* ------------------------------------------------------------------ *)
(* The matching core                                                    *)
(* ------------------------------------------------------------------ *)

(** Match [incoming_qty] of an aggressor on [side] against the opposite book,
    honouring price-time priority, optionally bounded by [limit_price]
    ([None] = market). Returns the trades produced (in execution order) and the
    quantity left unfilled. Mutates the book: consumed resting orders shrink or
    disappear. *)
let match_against (t : t) (taker_id : order_id) (side : side)
    (limit_price : price option) (incoming_qty : quantity) :
    trade list * quantity =
  let opp = opposite side in
  let remaining = ref incoming_qty in
  let trades = ref [] in
  let continue = ref true in
  while !continue && !remaining > 0 do
    match best_level t opp with
    | None -> continue := false (* opposite side empty *)
    | Some lvl ->
        clean_front t opp lvl;
        if Price_map.find_opt lvl.price (book_for t opp) = None then
          (* clean_front may have emptied and removed the level *)
          ()
        else if not (crosses side limit_price lvl.price) then
          continue := false (* best price no longer crosses: stop *)
        else begin
          match Queue.peek_opt lvl.orders with
          | None -> clean_front t opp lvl
          | Some maker ->
              let fill = min !remaining maker.quantity in
              maker.quantity <- maker.quantity - fill;
              lvl.total <- lvl.total - fill;
              remaining := !remaining - fill;
              trades :=
                {
                  taker_id;
                  maker_id = maker.id;
                  price = lvl.price;
                  quantity = fill;
                }
                :: !trades;
              t.last_trade_price <- Some lvl.price;
              if maker.quantity <= 0 then (
                ignore (Queue.pop lvl.orders);
                Hashtbl.remove t.index maker.id;
                clean_front t opp lvl)
        end
  done;
  (List.rev !trades, !remaining)

(* ------------------------------------------------------------------ *)
(* How much can we fill? (for FOK pre-check)                            *)
(* ------------------------------------------------------------------ *)

(** Compute, without mutating, how much of [qty] could be filled immediately by
    an aggressor on [side] bounded by [limit_price]. Used to decide FOK before
    touching the book. Walks levels from best inward summing live quantity that
    crosses. *)
let fillable (t : t) (side : side) (limit_price : price option)
    (qty : quantity) : quantity =
  let opp = opposite side in
  let m = book_for t opp in
  (* Iterate in priority order: asks ascending (default), bids descending. *)
  let bindings =
    match opp with
    | Sell -> Price_map.bindings m (* ascending price = best ask first *)
    | Buy -> List.rev (Price_map.bindings m) (* descending = best bid first *)
  in
  let acc = ref 0 in
  (try
     List.iter
       (fun (price, lvl) ->
         if !acc >= qty then raise Exit;
         if not (crosses side limit_price price) then raise Exit;
         (* Sum only live quantity (skip cancelled), which [total] already
            tracks because cancel decrements it. *)
         acc := !acc + lvl.total)
       bindings
   with Exit -> ());
  min !acc qty

(* ------------------------------------------------------------------ *)
(* Command application                                                  *)
(* ------------------------------------------------------------------ *)

let validate_qty (q : quantity) : (unit, string) Stdlib.result =
  if q <= 0 then Error "quantity must be positive" else Ok ()

(** Apply a single command to the book, returning the trades and status. This is
    the engine's public entry point. *)
let apply (t : t) (cmd : command) : Types.result =
  match cmd with
  | Cancel { id } -> (
      match Hashtbl.find_opt t.index id with
      | None -> { trades = []; status = Cancel_unknown }
      | Some ro ->
          (* Lazy deletion: flag it and adjust the level's running total now, so
             depth queries stay accurate without us hunting the queue node. The
             node is physically removed when it reaches a queue front. *)
          if ro.cancelled then { trades = []; status = Cancel_unknown }
          else (
            ro.cancelled <- true;
            (match Price_map.find_opt ro.price (book_for t ro.side) with
             | Some lvl -> lvl.total <- lvl.total - ro.quantity
             | None -> ());
            Hashtbl.remove t.index id;
            { trades = []; status = Cancel_ok }))
  | Limit { id; side; price; quantity; tif } -> (
      match validate_qty quantity with
      | Error e -> { trades = []; status = Rejected e }
      | Ok () ->
          if Hashtbl.mem t.index id then
            { trades = []; status = Rejected "duplicate order id" }
          else if tif = FOK && fillable t side (Some price) quantity < quantity
          then { trades = []; status = Killed }
          else
            let trades, remaining =
              match_against t id side (Some price) quantity
            in
            let status =
              if remaining = 0 then Filled
              else
                match tif with
                | IOC | FOK -> Cancelled_remainder
                | GTC ->
                    let ro =
                      {
                        id;
                        side;
                        price;
                        quantity = remaining;
                        cancelled = false;
                      }
                    in
                    rest_order t ro;
                    if remaining = quantity then Resting
                    else Partially_filled remaining
            in
            { trades; status })
  | Market { id; side; quantity; tif = _ } -> (
      match validate_qty quantity with
      | Error e -> { trades = []; status = Rejected e }
      | Ok () ->
          (* A market order never rests: it is inherently IOC. We still honour
             FOK semantics if requested via a Limit; plain Market remainder is
             cancelled. *)
          let trades, remaining = match_against t id side None quantity in
          let status =
            if remaining = 0 then Filled
            else if remaining = quantity then Cancelled_remainder
            else Cancelled_remainder
          in
          { trades; status })

(* ------------------------------------------------------------------ *)
(* Introspection: depth snapshot                                        *)
(* ------------------------------------------------------------------ *)

(** Aggregate live quantity at each price level, best first, up to [depth]
    levels per side. Useful for tests and for printing the book. *)
let depth (t : t) (side : side) (depth : int) : (price * quantity) list =
  let m = book_for t side in
  let ordered =
    match side with
    | Buy -> List.rev (Price_map.bindings m)
    | Sell -> Price_map.bindings m
  in
  let rec take n = function
    | [] -> []
    | _ when n = 0 -> []
    | (price, lvl) :: rest ->
        if lvl.total > 0 then (price, lvl.total) :: take (n - 1) rest
        else take n rest
  in
  take depth ordered

let last_trade_price (t : t) : price option = t.last_trade_price

(** Render the top of book on both sides as a compact string for debugging. *)
let show_top_of_book (t : t) : string =
  let fmt = function Some p -> string_of_int p | None -> "-" in
  Printf.sprintf "bid %s | ask %s" (fmt (best_bid t)) (fmt (best_ask t))

(* ------------------------------------------------------------------ *)
(* Inline tests                                                         *)
(* ------------------------------------------------------------------ *)

let%expect_test "resting orders and top of book" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Buy; price = 100; quantity = 10; tif = GTC }));
  ignore (apply t (Limit { id = 2; side = Buy; price = 101; quantity = 5; tif = GTC }));
  ignore (apply t (Limit { id = 3; side = Sell; price = 105; quantity = 7; tif = GTC }));
  print_string (show_top_of_book t);
  [%expect {| bid 101 | ask 105 |}]

let%expect_test "a crossing order matches at the resting price" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Sell; price = 100; quantity = 10; tif = GTC }));
  let r = apply t (Limit { id = 2; side = Buy; price = 100; quantity = 4; tif = GTC }) in
  List.iter (fun tr -> print_endline (string_of_trade tr)) r.trades;
  Printf.printf "status: %s\n" (string_of_status r.status);
  [%expect {|
    TRADE taker=2 maker=1 qty=4 @ 100
    status: FILLED |}]

let%expect_test "price-time priority: same price matches oldest first" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Sell; price = 100; quantity = 5; tif = GTC }));
  ignore (apply t (Limit { id = 2; side = Sell; price = 100; quantity = 5; tif = GTC }));
  (* Buyer takes 7: should fully hit order 1 (5) then partially order 2 (2). *)
  let r = apply t (Limit { id = 3; side = Buy; price = 100; quantity = 7; tif = GTC }) in
  List.iter (fun tr -> print_endline (string_of_trade tr)) r.trades;
  [%expect {|
    TRADE taker=3 maker=1 qty=5 @ 100
    TRADE taker=3 maker=2 qty=2 @ 100 |}]

let%expect_test "better price matches first" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Sell; price = 102; quantity = 5; tif = GTC }));
  ignore (apply t (Limit { id = 2; side = Sell; price = 100; quantity = 5; tif = GTC }));
  (* Buyer crossing both should hit the cheaper ask (100) first. *)
  let r = apply t (Limit { id = 3; side = Buy; price = 102; quantity = 6; tif = GTC }) in
  List.iter (fun tr -> print_endline (string_of_trade tr)) r.trades;
  [%expect {|
    TRADE taker=3 maker=2 qty=5 @ 100
    TRADE taker=3 maker=1 qty=1 @ 102 |}]

let%expect_test "O(1) cancel removes liquidity" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Buy; price = 100; quantity = 10; tif = GTC }));
  let c = apply t (Cancel { id = 1 }) in
  Printf.printf "cancel: %s, top: %s\n" (string_of_status c.status) (show_top_of_book t);
  (* A sell crossing 100 should now find nothing. *)
  let r = apply t (Limit { id = 2; side = Sell; price = 100; quantity = 5; tif = GTC }) in
  Printf.printf "after: %s, trades: %d\n" (string_of_status r.status) (List.length r.trades);
  [%expect {|
    cancel: CANCEL_OK, top: bid - | ask 100
    after: RESTING, trades: 0 |}]

let%expect_test "IOC cancels the remainder" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Sell; price = 100; quantity = 3; tif = GTC }));
  let r = apply t (Limit { id = 2; side = Buy; price = 100; quantity = 10; tif = IOC }) in
  Printf.printf "status: %s, filled trades: %d, top: %s\n"
    (string_of_status r.status) (List.length r.trades) (show_top_of_book t);
  [%expect {| status: CANCELLED_REMAINDER, filled trades: 1, top: bid - | ask - |}]

let%expect_test "FOK kills when it cannot fully fill" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Sell; price = 100; quantity = 3; tif = GTC }));
  let r = apply t (Limit { id = 2; side = Buy; price = 100; quantity = 10; tif = FOK }) in
  Printf.printf "status: %s, trades: %d, ask still: %s\n"
    (string_of_status r.status) (List.length r.trades)
    (match best_ask t with Some p -> string_of_int p | None -> "-");
  [%expect {| status: KILLED, trades: 0, ask still: 100 |}]

let%expect_test "FOK fills fully when it can" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Sell; price = 100; quantity = 6; tif = GTC }));
  ignore (apply t (Limit { id = 2; side = Sell; price = 101; quantity = 6; tif = GTC }));
  let r = apply t (Limit { id = 3; side = Buy; price = 101; quantity = 10; tif = FOK }) in
  Printf.printf "status: %s, trades: %d\n" (string_of_status r.status) (List.length r.trades);
  [%expect {| status: FILLED, trades: 2 |}]

let%expect_test "market order sweeps the book" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Sell; price = 100; quantity = 4; tif = GTC }));
  ignore (apply t (Limit { id = 2; side = Sell; price = 103; quantity = 4; tif = GTC }));
  let r = apply t (Market { id = 3; side = Buy; quantity = 6; tif = IOC }) in
  List.iter (fun tr -> print_endline (string_of_trade tr)) r.trades;
  Printf.printf "status: %s\n" (string_of_status r.status);
  [%expect {|
    TRADE taker=3 maker=1 qty=4 @ 100
    TRADE taker=3 maker=2 qty=2 @ 103
    status: FILLED |}]

let%expect_test "depth snapshot aggregates levels" =
  let t = create () in
  ignore (apply t (Limit { id = 1; side = Buy; price = 100; quantity = 10; tif = GTC }));
  ignore (apply t (Limit { id = 2; side = Buy; price = 100; quantity = 5; tif = GTC }));
  ignore (apply t (Limit { id = 3; side = Buy; price = 99; quantity = 8; tif = GTC }));
  List.iter
    (fun (p, q) -> Printf.printf "%d:%d " p q)
    (depth t Buy 5);
  [%expect {| 100:15 99:8 |}]
