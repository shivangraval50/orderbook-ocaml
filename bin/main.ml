(** Command-line driver for the order book.

    Usage:
      orderbook              interactive: type protocol lines, see replies
      orderbook replay FILE  apply each line of FILE in order, print replies

    The interactive mode is the quickest way to feel the engine: type
    [LIMIT SELL 100 10] then [LIMIT BUY 100 4] and watch the trade print. Type
    [book] to see the current depth, [quit] to exit. *)

let print_depth (e : Orderbook.Engine.t) : unit =
  let b = Orderbook.Engine.book e in
  let show side label =
    let d = Orderbook.Order_book.depth b side 5 in
    let s =
      d
      |> List.map (fun (p, q) -> Printf.sprintf "%d x%d" p q)
      |> String.concat ", "
    in
    Printf.printf "  %s: %s\n" label (if s = "" then "(empty)" else s)
  in
  show Orderbook.Types.Sell "asks";
  show Orderbook.Types.Buy "bids"

let interactive () =
  let e = Orderbook.Engine.create () in
  print_endline "Order book. Commands: LIMIT/MARKET/CANCEL, 'book', 'quit'.";
  let rec loop () =
    print_string "> ";
    flush stdout;
    match In_channel.input_line stdin with
    | None -> print_newline ()
    | Some line -> (
        match String.trim line with
        | "" -> loop ()
        | "quit" | "q" -> ()
        | "book" ->
            print_depth e;
            loop ()
        | l ->
            print_endline (Orderbook.Engine.handle_line e l);
            loop ())
  in
  loop ()

let replay path =
  let e = Orderbook.Engine.create () in
  let ic = open_in path in
  (try
     while true do
       let line = input_line ic in
       if String.trim line <> "" then (
         Printf.printf "> %s\n" line;
         print_endline (Orderbook.Engine.handle_line e line))
     done
   with End_of_file -> ());
  close_in ic

let () =
  match Array.to_list Sys.argv with
  | [ _ ] -> interactive ()
  | [ _; "replay"; path ] -> replay path
  | _ ->
      prerr_endline "usage: orderbook [replay FILE]";
      exit 1
