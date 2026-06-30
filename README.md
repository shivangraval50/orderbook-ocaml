# Limit Order Book & Matching Engine (OCaml)

A price-time-priority limit order book with a matching engine, written in OCaml. It supports limit, market, and cancel orders with good-till-cancelled (GTC), immediate-or-cancel (IOC), and fill-or-kill (FOK) semantics, is validated with property-based tests, benchmarked, and exposed over the network through an [Eio](https://github.com/ocaml-multicore/eio)-based TCP gateway.

The focus is the part that matters in this domain: choosing data structures so that the operations a venue performs constantly — find the best price, match in time order, cancel a specific order — are each as cheap as they can be, and proving with randomized tests that the engine never violates its invariants.

## Matching semantics

Orders match by **price-time priority**: better-priced orders trade first, and among orders at the same price, the one that arrived earlier trades first. An execution occurs at the **resting (passive) order's price** — the standard convention that the order already on the book sets the price.

| Order | Meaning |
|-------|---------|
| `Limit` GTC | Match what crosses; rest the remainder on the book. |
| `Limit` IOC | Match what crosses immediately; cancel the remainder (never rests). |
| `Limit` FOK | If the full quantity can be filled immediately, do so; otherwise do nothing. |
| `Market` | Cross arbitrarily far into the book for the requested quantity; remainder cancelled (markets never rest). |
| `Cancel` | Remove a resting order by id. |

## Data structures, and why

Three structures cooperate (see the module docs in `lib/order_book.ml` for the full reasoning):

1. **Two price-indexed maps** (`bids`, `asks`), each a balanced-tree `Map` from price to a price level. The best bid is the map's maximum key; the best ask is its minimum — both O(log L) for L distinct price levels, including reading the top of book.

2. **A FIFO queue per price level** (`Queue`), so time priority within a level is just "front of the queue is oldest." Enqueue and dequeue are O(1).

3. **An order-id → record hashtable**, mapping each live order's id to the *same mutable record* held in a queue. Cancellation is therefore O(1): find the record, flag it. Cancelled orders are removed **lazily** — flagged in place and skipped/discarded when they reach the front during matching — because splicing a node out of the middle of a FIFO queue would be O(n). Both the cancel path and the match path stay on their fast routes.

Prices and quantities are **integers** (ticks and lots), never floats: floating-point rounding is unacceptable when matching money.

### A noted tradeoff

Using a `Map` gives O(log L) best-price access. A venue with a bounded, known tick range often uses an **array indexed by tick** for O(1) access to any level and to the best price (tracked with a moving pointer). The `Map` approach is chosen here for clarity and because it handles an unbounded price range without preallocation; swapping in a tick array is the natural next optimization and is localized to `order_book.ml`.

## Build and run

Requires OCaml ≥ 5.1 with opam and dune.

```bash
opam install . --deps-only --with-test    # alcotest, qcheck, ppx_expect, eio
dune build
dune runtest                              # inline + property tests
```

### Interactive

```bash
dune exec bin/main.exe
> LIMIT SELL 100 10
ACCEPTED id=1
RESTING
> LIMIT BUY 100 4
ACCEPTED id=2
TRADE taker=2 maker=1 qty=4 @ 100
FILLED
> book
  asks: 100 x6
  bids: (empty)
> quit
```

### Replay a session file

```bash
dune exec bin/main.exe -- replay examples/session.txt
```

## The networked gateway (Eio)

`gateway/` runs a TCP server on `127.0.0.1:9000`. Each connection is handled in its own Eio fibre under a structured-concurrency `Switch`; all connections share one order book, so orders from different clients meet in the same engine — as on a real venue.

```bash
dune exec gateway/gateway.exe      # in one terminal
nc localhost 9000                  # in another
LIMIT SELL 100 10
LIMIT BUY 100 4
```

**Why Eio:** direct-style concurrency (no monadic `>>=` threading), structured concurrency that scopes every fibre's lifetime, and it is where modern OCaml — and Jane Street's own ecosystem — is heading. Because fibres on a single domain are cooperatively scheduled and only yield at I/O points, each `handle_line` call runs to completion before any other fibre observes the book: a serialized command stream with no explicit locking, which is the right model for a matching engine. Scaling across domains would add a single matching domain fed by a queue; see *Future work*.

## Testing

The **property tests** (`test/`, via QCheck) generate random sequences of up to 200 mixed commands and assert invariants that must hold after *every* step:

- **No crossed book** — after each command, best bid < best ask. A crossed book means a match was missed.
- **Trades are positive and bounded** — no zero/negative fills, no order over-filled.
- **Executions respect taker limits** — every trade price is one the aggressor accepted (≤ its limit for a buy, ≥ for a sell).
- **Determinism** — replaying a command sequence reproduces identical trades.

Plus inline `[%expect_test]` blocks in each module and hand-written unit tests for the specific semantics (time priority, FOK kill/fill, cancel, market sweep).

```bash
dune runtest
```

## Benchmarks

```bash
dune exec bench/bench.exe            # default n = 1,000,000
dune exec bench/bench.exe 5000000    # custom n
```

Measures the three hot-path operations — resting inserts, matching sweeps, and O(1) cancels — and reports operations per second. (Hand-rolled wall-clock timing; swap in `core_bench` for rigorous statistics via a one-line dune change.)

## Project layout

```
orderbook-ocaml/
├── lib/
│   ├── types.ml         core domain types (sides, orders, trades, results)
│   ├── order_book.ml    the book + matching engine (the heart)
│   ├── protocol.ml      line-oriented text protocol (parse/format)
│   └── engine.ml        session layer: id assignment, protocol <-> book
├── bin/                 interactive CLI + session replay
├── gateway/             Eio TCP server
├── bench/               throughput microbenchmarks
├── test/                alcotest unit tests + qcheck property tests
└── examples/            a sample protocol session
```

## Future work

- **Tick-array levels** for O(1) best-price access over a bounded price range.
- **Multi-domain scaling**: a dedicated matching domain fed an MPSC command queue, preserving total order while parallelizing I/O.
- **Self-trade prevention**, **stop / iceberg order types**, and **market-data fan-out** (publishing the depth book to subscribers).

## License

MIT — see [LICENSE](LICENSE).
