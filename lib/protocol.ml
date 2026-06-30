(** A tiny line-oriented text protocol shared by the CLI and the TCP gateway.

    Keeping parsing/printing here (rather than in the gateway) means the exact
    same protocol is exercised by the unit tests, the interactive CLI, and the
    network server — so the network path has no untested surface of its own.

    Grammar (one command per line, whitespace-separated, case-insensitive
    keywords):

    {v
      LIMIT  <BUY|SELL> <price> <qty> [GTC|IOC|FOK]   (default GTC)
      MARKET <BUY|SELL> <qty> [IOC|FOK]               (default IOC)
      CANCEL <id>
    v}

    Order ids are assigned by the engine wrapper (see {!Engine}) rather than the
    client, so clients never have to coordinate ids; [CANCEL] refers to an id the
    server previously returned. *)

open Types

type parsed =
  | P_limit of { side : side; price : price; quantity : quantity; tif : time_in_force }
  | P_market of { side : side; quantity : quantity; tif : time_in_force }
  | P_cancel of { id : order_id }

let parse_side (s : string) : (side, string) Stdlib.result =
  match String.uppercase_ascii s with
  | "BUY" | "B" -> Ok Buy
  | "SELL" | "S" -> Ok Sell
  | other -> Error (Printf.sprintf "bad side %S" other)

let parse_tif (s : string) : (time_in_force, string) Stdlib.result =
  match String.uppercase_ascii s with
  | "GTC" -> Ok GTC
  | "IOC" -> Ok IOC
  | "FOK" -> Ok FOK
  | other -> Error (Printf.sprintf "bad time-in-force %S" other)

let parse_int (what : string) (s : string) : (int, string) Stdlib.result =
  match int_of_string_opt s with
  | Some n -> Ok n
  | None -> Error (Printf.sprintf "bad %s %S" what s)

let ( let* ) r f = match r with Ok x -> f x | Error e -> Error e

(** Parse a single line into a {!parsed} command, or an error message. *)
let parse_line (line : string) : (parsed, string) Stdlib.result =
  let tokens =
    line |> String.trim
    |> String.split_on_char ' '
    |> List.filter (fun s -> s <> "")
  in
  match tokens with
  | [] -> Error "empty line"
  | cmd :: rest -> (
      match String.uppercase_ascii cmd with
      | "LIMIT" -> (
          match rest with
          | [ side; price; qty ] | [ side; price; qty; _ ] ->
              let* side = parse_side side in
              let* price = parse_int "price" price in
              let* quantity = parse_int "quantity" qty in
              let* tif =
                match rest with
                | [ _; _; _; t ] -> parse_tif t
                | _ -> Ok GTC
              in
              Ok (P_limit { side; price; quantity; tif })
          | _ -> Error "usage: LIMIT <BUY|SELL> <price> <qty> [GTC|IOC|FOK]")
      | "MARKET" -> (
          match rest with
          | [ side; qty ] | [ side; qty; _ ] ->
              let* side = parse_side side in
              let* quantity = parse_int "quantity" qty in
              let* tif =
                match rest with [ _; _; t ] -> parse_tif t | _ -> Ok IOC
              in
              Ok (P_market { side; quantity; tif })
          | _ -> Error "usage: MARKET <BUY|SELL> <qty> [IOC|FOK]")
      | "CANCEL" -> (
          match rest with
          | [ id ] ->
              let* id = parse_int "id" id in
              Ok (P_cancel { id })
          | _ -> Error "usage: CANCEL <id>")
      | other -> Error (Printf.sprintf "unknown command %S" other))

(** Render a result as a line (or several) for sending back to a client. *)
let format_result (assigned_id : order_id option) (r : Types.result) : string =
  let buf = Buffer.create 64 in
  (match assigned_id with
   | Some id -> Buffer.add_string buf (Printf.sprintf "ACCEPTED id=%d\n" id)
   | None -> ());
  List.iter
    (fun tr -> Buffer.add_string buf (string_of_trade tr ^ "\n"))
    r.trades;
  Buffer.add_string buf (string_of_status r.status);
  Buffer.contents buf

let%expect_test "parse limit with and without tif" =
  let show = function
    | Ok (P_limit { side; price; quantity; tif }) ->
        Printf.printf "LIMIT %s %d %d %s\n" (string_of_side side) price quantity
          (string_of_tif tif)
    | Ok _ -> print_endline "other"
    | Error e -> print_endline ("error: " ^ e)
  in
  show (parse_line "LIMIT BUY 100 10");
  show (parse_line "limit sell 105 7 IOC");
  [%expect {|
    LIMIT BUY 100 10 GTC
    LIMIT SELL 105 7 IOC |}]

let%expect_test "parse market and cancel" =
  let show = function
    | Ok (P_market { side; quantity; tif }) ->
        Printf.printf "MARKET %s %d %s\n" (string_of_side side) quantity (string_of_tif tif)
    | Ok (P_cancel { id }) -> Printf.printf "CANCEL %d\n" id
    | Ok _ -> print_endline "other"
    | Error e -> print_endline ("error: " ^ e)
  in
  show (parse_line "MARKET BUY 50");
  show (parse_line "CANCEL 42");
  [%expect {|
    MARKET BUY 50 IOC
    CANCEL 42 |}]

let%expect_test "parse errors are reported" =
  let show = function Ok _ -> print_endline "ok" | Error e -> print_endline e in
  show (parse_line "LIMIT SIDEWAYS 100 10");
  show (parse_line "FROBNICATE 1 2 3");
  show (parse_line "");
  [%expect {|
    bad side "SIDEWAYS"
    unknown command "FROBNICATE"
    empty line |}]
