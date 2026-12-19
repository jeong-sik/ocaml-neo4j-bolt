(** The Eio client against fake Bolt servers on 127.0.0.1: one behind TLS
    with a self-signed certificate made here, one in plain TCP. Each server
    answers the Bolt handshake with version 5.0 and HELLO with SUCCESS, and
    records the HELLO it read. *)

module B = Neo4j_bolt_eio.Bolt

let password = "s3cret-pass-7d1f"
let bolt_magic = "\x60\x60\xB0\x17"
let bolt_5_0 = "\x00\x00\x00\x05"

(* What one server connection saw. *)
type seen = {
  mutable first_bytes : string option;  (* the first 4 bytes, after TLS if any *)
  mutable hello : (string * Packstream.value) list option;
  mutable failure : string option;
}

let fresh () = { first_bytes = None; hello = None; failure = None }

let serve_bolt seen flow =
  let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
  let first = Eio.Buf_read.take 4 reader in
  seen.first_bytes <- Some first;
  if first = bolt_magic then begin
    ignore (Eio.Buf_read.take 16 reader : string);
    Eio.Flow.copy_string bolt_5_0 flow;
    match B.recv_message reader with
    | Ok (tag, [ Packstream.Map fields ]) when tag = B.Tag.hello ->
      seen.hello <- Some fields;
      B.send_message flow B.Tag.success [ Packstream.Map [ ("server", Packstream.String "fake/5.0") ] ]
    | Ok (tag, _) -> seen.failure <- Some (Printf.sprintf "unexpected message tag %d" tag)
    | Error e -> seen.failure <- Some (B.error_to_string e)
  end

let self_signed_certificate () =
  (* No subject name: x509 changed the type of a common name in 1.2, and
     bolt+ssc:// does not look at the name anyway. *)
  let key = X509.Private_key.generate `P256 in
  let csr =
    match X509.Signing_request.create [] key with
    | Ok csr -> csr
    | Error (`Msg m) -> Alcotest.failf "signing request: %s" m
  in
  let date year =
    match Ptime.of_date (year, 1, 1) with
    | Some t -> t
    | None -> Alcotest.failf "no date for %d" year
  in
  match X509.Signing_request.sign csr ~valid_from:(date 2020) ~valid_until:(date 2100) key [] with
  | Ok cert -> (cert, key)
  | Error e -> Alcotest.failf "self-signing: %a" X509.Validation.pp_signature_error e

let tls_server_settings () =
  let cert, key = self_signed_certificate () in
  match Tls.Config.server ~certificates:(`Single ([ cert ], key)) () with
  | Ok settings -> settings
  | Error (`Msg m) -> Alcotest.failf "server settings: %s" m

(* Run [client ~port] against one server connection, and return what the
   client got and what the server saw. The server stops when the client
   returns. *)
let against_server ~tls client =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let listening =
    Eio.Net.listen ~sw ~backlog:1 ~reuse_addr:true net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listening with
    | `Tcp (_, port) -> port
    | `Unix path -> Alcotest.failf "listening on %s, not TCP" path
  in
  let seen = fresh () in
  let server () =
    let socket, _ = Eio.Net.accept ~sw listening in
    (try
       match tls with
       | None -> serve_bolt seen socket
       | Some settings -> serve_bolt seen (Tls_eio.server_of_flow settings socket)
     with
     | Eio.Cancel.Cancelled _ as e -> raise e
     | exn -> seen.failure <- Some (Printexc.to_string exn));
    Eio.Flow.shutdown socket `All;
    Eio.Fiber.await_cancel ()
  in
  let result =
    Eio.Fiber.first server (fun () ->
      B.connect_uri ~sw ~net ~clock ~uri:(client port) ~username:"neo4j" ~password
        ~timeout_s:5.0 ())
  in
  (result, seen)

let credentials seen =
  match seen.hello with
  | Some fields ->
    (match List.assoc_opt "credentials" fields with
     | Some (Packstream.String s) -> Some s
     | _ -> None)
  | None -> None

let expect_connected = function
  | Ok conn -> conn
  | Error e -> Alcotest.failf "connect failed: %s" (B.error_to_string e)

let expect_refused = function
  | Ok conn -> Alcotest.failf "connected: %s" (B.connection_info conn)
  | Error e -> e

let tls_self_signed_connects () =
  let result, seen =
    against_server ~tls:(Some (tls_server_settings ()))
      (Printf.sprintf "bolt+ssc://127.0.0.1:%d")
  in
  let conn = expect_connected result in
  Alcotest.(check bool) "is_tls_connection" true (B.is_tls_connection conn);
  Alcotest.(check int) "Bolt major version" 5 conn.version.major;
  Alcotest.(check (option string)) "server read the Bolt magic inside TLS" (Some bolt_magic) seen.first_bytes;
  Alcotest.(check (option string)) "password arrived" (Some password) (credentials seen);
  Alcotest.(check (option string)) "server saw no error" None seen.failure

let tls_verified_refuses_self_signed () =
  let result, seen =
    against_server ~tls:(Some (tls_server_settings ()))
      (Printf.sprintf "bolt+s://127.0.0.1:%d")
  in
  ignore (expect_refused result : B.error);
  Alcotest.(check (option string)) "no Bolt bytes reached the server" None seen.first_bytes;
  Alcotest.(check (option string)) "no password reached the server" None (credentials seen)

(* The bug this test guards: TLS was asked for, the client spoke plain TCP
   anyway and sent the password to whoever listened. *)
let tls_never_falls_back_to_plaintext scheme () =
  let result, seen =
    against_server ~tls:None (fun port -> Printf.sprintf "%s://127.0.0.1:%d" scheme port)
  in
  ignore (expect_refused result : B.error);
  Alcotest.(check bool) "first bytes are not the Bolt magic" true
    (seen.first_bytes <> Some bolt_magic);
  Alcotest.(check (option string)) "no password reached the server" None (credentials seen)

let plain_still_connects () =
  let result, seen = against_server ~tls:None (Printf.sprintf "bolt://127.0.0.1:%d") in
  let conn = expect_connected result in
  Alcotest.(check bool) "is_tls_connection" false (B.is_tls_connection conn);
  Alcotest.(check (option string)) "password arrived" (Some password) (credentials seen);
  Alcotest.(check (option string)) "server saw no error" None seen.failure

let unknown_scheme_sends_nothing () =
  let result, seen = against_server ~tls:None (Printf.sprintf "neo4j+s://127.0.0.1:%d") in
  (match expect_refused result with
   | B.ConfigError _ -> ()
   | e -> Alcotest.failf "expected a configuration error, got %s" (B.error_to_string e));
  Alcotest.(check (option string)) "nothing reached the server" None seen.first_bytes

let tls_server_name_checked () =
  let config host = { B.host; port = 7687; username = "neo4j"; password = "";
                      timeout_s = 1.0; tls_mode = B.TLSSelfSigned } in
  (match B.tls_settings (config "db.example.com") with
   | Ok (Some _) -> ()
   | Ok None -> Alcotest.fail "no TLS settings for bolt+ssc"
   | Error m -> Alcotest.failf "host name refused: %s" m);
  match B.tls_settings (config "not a host name") with
  | Ok _ -> Alcotest.fail "accepted a host with spaces as a TLS server name"
  | Error _ -> ()

let () =
  Mirage_crypto_rng_unix.use_default ();
  (* bolt+ssc:// is refused unless the program opts in. *)
  Unix.putenv "ALLOW_INSECURE_TLS" "1";
  Alcotest.run "Eio TLS" [
    "tls", [
      ("bolt+ssc:// speaks TLS and authenticates", `Quick, tls_self_signed_connects);
      ("bolt+s:// refuses a certificate no CA signed", `Quick, tls_verified_refuses_self_signed);
      ("bolt+s:// never falls back to plaintext", `Quick, tls_never_falls_back_to_plaintext "bolt+s");
      ("bolt+ssc:// never falls back to plaintext", `Quick, tls_never_falls_back_to_plaintext "bolt+ssc");
      ("TLS server name is checked", `Quick, tls_server_name_checked);
    ];
    "plain", [
      ("bolt:// still connects", `Quick, plain_still_connects);
      ("unknown scheme sends nothing", `Quick, unknown_scheme_sends_nothing);
    ];
  ]
