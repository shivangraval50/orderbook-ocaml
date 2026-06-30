(** A networked TCP gateway for the order book, built on {b Eio} — OCaml 5's
    effects-based, direct-style concurrency library.

    Why Eio: it expresses concurrency with ordinary-looking, direct-style code
    (no monadic [>>=] threading), uses {e structured concurrency} (a
    {!Eio.Switch} scopes the lifetime of every fibre so nothing leaks), and is
    the direction the modern OCaml ecosystem — and Jane Street's own tooling —
    is heading. Each accepted connection runs in its own fibre; all connections
    share one {!Orderbook.Engine.t}, so orders from different clients meet in the
    same book, exactly as on a real venue.

    Protocol: line-oriented text (see {!Orderbook.Protocol}). Connect with
    netcat and type commands:

    {v
      $ nc localhost 9000
      LIMIT SELL 100 10
      ACCEPTED id=1
      RESTING
      LIMIT BUY 100 4
      ACCEPTED id=2
      TRADE taker=2 maker=1 qty=4 @ 100
      FILLED
    v}

    {b Concurrency note.} The engine is single-threaded and not internally
    locked. Eio fibres on a single domain are cooperatively scheduled and only
    yield at explicit suspension points (I/O), so a fibre that calls
    [Engine.handle_line] runs it to completion before any other fibre observes
    the book — giving us a serialized command stream without explicit locking,
    which is the correct model for a matching engine (a venue applies orders in
    a single total order). Spanning multiple domains would require a mutex or a
    single dedicated matching domain fed by a queue; that is noted as future
    work in the README. *)

let port = 9000

(** Serve one client connection: read lines, apply each to the shared engine,
    write back the reply. Runs in its own fibre. *)
let handle_client (engine : Orderbook.Engine.t) flow addr =
  Eio.traceln "client connected: %a" Eio.Net.Sockaddr.pp addr;
  let buf = Eio.Buf_read.of_flow flow ~max_size:1_000_000 in
  let rec loop () =
    match Eio.Buf_read.line buf with
    | exception End_of_file ->
        Eio.traceln "client disconnected: %a" Eio.Net.Sockaddr.pp addr
    | line ->
        let reply = Orderbook.Engine.handle_line engine line in
        Eio.Flow.copy_string (reply ^ "\n") flow;
        loop ()
  in
  loop ()

let run ~net ~sw engine =
  let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
  let socket = Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true net addr in
  Eio.traceln "order book gateway listening on tcp://127.0.0.1:%d" port;
  let rec accept_loop () =
    Eio.Net.accept_fork ~sw socket
      ~on_error:(fun ex -> Eio.traceln "connection error: %a" Fmt.exn ex)
      (fun flow addr -> handle_client engine flow addr);
    accept_loop ()
  in
  accept_loop ()

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let engine = Orderbook.Engine.create () in
  run ~net:(Eio.Stdenv.net env) ~sw engine
