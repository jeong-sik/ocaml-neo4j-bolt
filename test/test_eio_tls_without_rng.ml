(** Without a random number generator, a TLS connection is refused before
    anything is sent, and the error says how to set one. This runs in its own
    process: once a generator is set it cannot be unset. *)

module B = Neo4j_bolt_eio.Bolt

let contains sub s =
  let n = String.length sub in
  let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
  at 0

let refused_with_instructions scheme () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  match
    B.connect_uri ~sw ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env)
      ~uri:(scheme ^ "://127.0.0.1:9") ~username:"neo4j" ~password:"pw" ()
  with
  | Ok conn -> Alcotest.failf "connected: %s" (B.connection_info conn)
  | Error (B.ConfigError message) ->
    Alcotest.(check bool) "names Mirage_crypto_rng_unix.use_default" true
      (contains "Mirage_crypto_rng_unix.use_default" message)
  | Error e -> Alcotest.failf "expected a configuration error, got %s" (B.error_to_string e)

let () =
  Unix.putenv "ALLOW_INSECURE_TLS" "1";
  Alcotest.run "Eio TLS without RNG" [
    "rng", [
      ("bolt+s://", `Quick, refused_with_instructions "bolt+s");
      ("bolt+ssc://", `Quick, refused_with_instructions "bolt+ssc");
    ];
  ]
