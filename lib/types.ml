(** Core domain types for the order book.

    These are deliberately small, total, and free of behaviour: every other
    module operates on them. Prices and quantities are integers — in a real
    venue prices are represented in the smallest tradeable increment ("ticks")
    and quantities in the smallest lot, never floats, because floating-point
    rounding is unacceptable when matching money. We follow that discipline
    here: an integer [price] is a number of ticks, an integer [quantity] is a
    number of lots. *)

type side =
  | Buy
  | Sell

let opposite = function Buy -> Sell | Sell -> Buy

let string_of_side = function Buy -> "BUY" | Sell -> "SELL"

(** A monotonically increasing identifier assigned to each accepted order. Used
    as the key for O(1) cancellation and to break time priority ties
    deterministically (lower id = entered earlier). *)
type order_id = int

(** Prices and quantities are integers (ticks and lots respectively). *)
type price = int
type quantity = int

(** How long an order may rest and how aggressively it must execute.

    - [GTC] (good-till-cancelled): rest on the book until filled or cancelled.
    - [IOC] (immediate-or-cancel): match what it can right now; cancel any
      remainder instead of resting.
    - [FOK] (fill-or-kill): match in full immediately or do nothing at all
      (no partial fills, nothing rests). *)
type time_in_force =
  | GTC
  | IOC
  | FOK

let string_of_tif = function GTC -> "GTC" | IOC -> "IOC" | FOK -> "FOK"

(** Order kinds accepted by the engine.

    A [Limit] order has a price beyond which it will not trade. A [Market] order
    has no price limit and takes whatever liquidity exists (modelled here as
    crossing arbitrarily far into the book). A [Cancel] references a previously
    accepted order by id. *)
type command =
  | Limit of {
      id : order_id;
      side : side;
      price : price;
      quantity : quantity;
      tif : time_in_force;
    }
  | Market of {
      id : order_id;
      side : side;
      quantity : quantity;
      tif : time_in_force;  (** GTC is treated as IOC for market orders *)
    }
  | Cancel of { id : order_id }

(** A resting order as stored on a price level. The remaining quantity is
    mutable so partial fills can decrement it in place without reallocating the
    queue node. *)
type resting_order = {
  id : order_id;
  side : side;
  price : price;
  mutable quantity : quantity;  (** remaining, > 0 while live *)
  mutable cancelled : bool;  (** lazy-deletion flag, see {!Order_book} *)
}

(** A trade (execution) produced when an aggressor matches a resting order.
    [price] is the resting order's price — the standard convention that the
    passive (resting) side sets the execution price. *)
type trade = {
  taker_id : order_id;
  maker_id : order_id;
  price : price;
  quantity : quantity;
}

let string_of_trade (t : trade) : string =
  Printf.sprintf "TRADE taker=%d maker=%d qty=%d @ %d" t.taker_id t.maker_id
    t.quantity t.price

(** The outcome of submitting a command: the trades it generated (possibly
    none), and what happened to the order itself. *)
type order_status =
  | Filled  (** fully executed *)
  | Partially_filled of quantity  (** executed some; this much rests on book *)
  | Resting  (** nothing executed; full quantity rests *)
  | Cancelled_remainder  (** IOC/market: unfilled remainder was cancelled *)
  | Killed  (** FOK: could not fill in full, so nothing happened *)
  | Cancel_ok  (** a Cancel command succeeded *)
  | Cancel_unknown  (** a Cancel referenced an unknown/already-gone id *)
  | Rejected of string  (** validation failure *)

let string_of_status = function
  | Filled -> "FILLED"
  | Partially_filled q -> Printf.sprintf "PARTIAL (resting %d)" q
  | Resting -> "RESTING"
  | Cancelled_remainder -> "CANCELLED_REMAINDER"
  | Killed -> "KILLED"
  | Cancel_ok -> "CANCEL_OK"
  | Cancel_unknown -> "CANCEL_UNKNOWN"
  | Rejected reason -> Printf.sprintf "REJECTED (%s)" reason

type result = {
  trades : trade list;
  status : order_status;
}
