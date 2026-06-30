(** A thin session layer over {!Order_book}.

    The raw {!Order_book.apply} takes a {!Types.command} whose order id the
    caller must supply. In a real venue the {e exchange} assigns ids, not the
    client; this wrapper does that, turning a parsed protocol command (which has
    no id) into an engine command (which does), and remembering the next id to
    hand out. One {!t} represents one order book plus its id counter — shared by
    the CLI and by each gateway connection that operates on the same book. *)

open Types

type t = {
  book : Order_book.t;
  mutable next_id : order_id;
}

let create () : t = { book = Order_book.create (); next_id = 1 }

let fresh_id (e : t) : order_id =
  let id = e.next_id in
  e.next_id <- id + 1;
  id

(** Apply a parsed protocol command. For new orders we mint an id and return it
    (so the client can later cancel); cancels carry the client-supplied id and
    return [None]. *)
let apply_parsed (e : t) (p : Protocol.parsed) : order_id option * Types.result =
  match p with
  | Protocol.P_limit { side; price; quantity; tif } ->
      let id = fresh_id e in
      (Some id, Order_book.apply e.book (Limit { id; side; price; quantity; tif }))
  | Protocol.P_market { side; quantity; tif } ->
      let id = fresh_id e in
      (Some id, Order_book.apply e.book (Market { id; side; quantity; tif }))
  | Protocol.P_cancel { id } ->
      (None, Order_book.apply e.book (Cancel { id }))

(** Parse and apply one line of protocol text, returning the reply line(s). This
    is the single function the network gateway calls per received line, which is
    why the gateway needs no order-book logic of its own. *)
let handle_line (e : t) (line : string) : string =
  match Protocol.parse_line line with
  | Error msg -> Printf.sprintf "ERROR %s" msg
  | Ok parsed ->
      let assigned, result = apply_parsed e parsed in
      Protocol.format_result assigned result

let book (e : t) : Order_book.t = e.book

let%expect_test "engine assigns ids and matches across lines" =
  let e = create () in
  print_endline (handle_line e "LIMIT SELL 100 10 GTC");
  print_endline "---";
  print_endline (handle_line e "LIMIT BUY 100 4 GTC");
  [%expect {|
    ACCEPTED id=1
    RESTING
    ---
    ACCEPTED id=2
    TRADE taker=2 maker=1 qty=4 @ 100
    FILLED |}]

let%expect_test "engine handles cancel by id" =
  let e = create () in
  print_endline (handle_line e "LIMIT BUY 100 10 GTC");
  print_endline (handle_line e "CANCEL 1");
  print_endline (handle_line e "CANCEL 1");
  [%expect {|
    ACCEPTED id=1
    RESTING
    CANCEL_OK
    CANCEL_UNKNOWN |}]
