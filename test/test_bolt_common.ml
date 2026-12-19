(** URI and environment parsing shared by the Lwt and Eio clients *)

module C = Bolt_common

let tls_mode =
  Alcotest.testable
    (fun fmt v -> Format.pp_print_string fmt (C.tls_mode_to_string v))
    ( = )

let endpoint = Alcotest.(triple string int tls_mode)

let config =
  Alcotest.testable
    (fun fmt (c : C.config) ->
      Format.fprintf fmt "{host=%s; port=%d; username=%s; password=<%d bytes>; timeout_s=%g; tls_mode=%s}"
        c.host c.port c.username (String.length c.password) c.timeout_s
        (C.tls_mode_to_string c.tls_mode))
    ( = )

let accepts uri expected () =
  Alcotest.(check (result endpoint string)) uri (Ok expected) (C.parse_uri uri)

let rejects uri () =
  match C.parse_uri uri with
  | Ok (host, port, mode) ->
    Alcotest.failf "%S was read as %s:%d (%s)" uri host port (C.tls_mode_to_string mode)
  | Error _ -> ()

(* A URI may carry a password; an error about it must not repeat it. *)
let error_hides_the_uri uri () =
  match C.parse_uri uri with
  | Ok _ -> Alcotest.failf "%s was accepted" uri
  | Error message ->
    let contains sub s =
      let n = String.length sub in
      let rec at i = i + n <= String.length s && (String.sub s i n = sub || at (i + 1)) in
      at 0
    in
    Alcotest.(check bool) "message names no password" false (contains "hunter2" message)

let lookup pairs name = List.assoc_opt name pairs

let env_defaults () =
  Alcotest.(check (result config string)) "no variables"
    (Ok { C.host = "localhost"; port = 7687; username = "neo4j"; password = "";
          timeout_s = 30.0; tls_mode = C.NoTLS })
    (C.config_from_lookup (lookup []))

let env_uri_wins () =
  Alcotest.(check (result config string)) "NEO4J_URI over NEO4J_HOST"
    (Ok { C.host = "db.example.com"; port = 7000; username = "reader"; password = "pw";
          timeout_s = 2.5; tls_mode = C.TLS })
    (C.config_from_lookup (lookup [
       ("NEO4J_URI", "bolt+s://db.example.com:7000");
       ("NEO4J_HOST", "ignored.example.com");
       ("NEO4J_USERNAME", "reader");
       ("NEO4J_PASSWORD", "pw");
       ("NEO4J_TIMEOUT", "2.5") ]))

let env_rejects pairs () =
  match C.config_from_lookup (lookup pairs) with
  | Ok c -> Alcotest.failf "accepted as %s:%d" c.host c.port
  | Error _ -> ()

let () =
  Alcotest.run "Bolt_common" [
    "parse_uri accepts", [
      ("bolt://", `Quick, accepts "bolt://localhost:7687" ("localhost", 7687, C.NoTLS));
      ("bolt+s://", `Quick, accepts "bolt+s://neo4j.example.com:7687" ("neo4j.example.com", 7687, C.TLS));
      ("bolts://", `Quick, accepts "bolts://neo4j.example.com:7687" ("neo4j.example.com", 7687, C.TLS));
      ("bolt+ssc://", `Quick, accepts "bolt+ssc://neo4j.example.com:7687" ("neo4j.example.com", 7687, C.TLSSelfSigned));
      ("scheme in capitals", `Quick, accepts "BOLT+S://db:7000" ("db", 7000, C.TLS));
      ("default port", `Quick, accepts "bolt://localhost" ("localhost", 7687, C.NoTLS));
      ("path ignored", `Quick, accepts "bolt://localhost:7687/neo4j" ("localhost", 7687, C.NoTLS));
      ("surrounding spaces", `Quick, accepts "  bolt://h:1  " ("h", 1, C.NoTLS));
    ];
    "parse_uri rejects", [
      ("neo4j+s:// asks for TLS", `Quick, rejects "neo4j+s://db.example.com:7687");
      ("neo4j://", `Quick, rejects "neo4j://db.example.com:7687");
      ("http://", `Quick, rejects "http://db.example.com:7687");
      ("no scheme", `Quick, rejects "localhost:7687");
      ("one slash", `Quick, rejects "bolt:/db:7687");
      ("no host", `Quick, rejects "bolt://");
      ("empty host", `Quick, rejects "bolt://:7687");
      ("port not a number", `Quick, rejects "bolt://db:abc");
      ("port with sign", `Quick, rejects "bolt://db:+80");
      ("port empty", `Quick, rejects "bolt://db:");
      ("port zero", `Quick, rejects "bolt://db:0");
      ("port too large", `Quick, rejects "bolt://db:70000");
      ("credentials in the URI", `Quick, rejects "bolt+s://neo4j:hunter2@db.example.com:7687");
      ("error hides the URI: bad scheme", `Quick, error_hides_the_uri "neo4j+s://neo4j:hunter2@db.example.com:7687");
      ("error hides the URI: credentials", `Quick, error_hides_the_uri "bolt+s://neo4j:hunter2@db.example.com:7687");
    ];
    "config_from_lookup", [
      ("defaults", `Quick, env_defaults);
      ("NEO4J_URI wins", `Quick, env_uri_wins);
      ("unknown scheme", `Quick, env_rejects [ ("NEO4J_URI", "neo4j+s://db:7687") ]);
      ("bad NEO4J_PORT", `Quick, env_rejects [ ("NEO4J_PORT", "abc") ]);
      ("NEO4J_TIMEOUT not a number", `Quick, env_rejects [ ("NEO4J_TIMEOUT", "soon") ]);
      ("NEO4J_TIMEOUT negative", `Quick, env_rejects [ ("NEO4J_TIMEOUT", "-1") ]);
      ("NEO4J_TIMEOUT nan", `Quick, env_rejects [ ("NEO4J_TIMEOUT", "nan") ]);
    ];
  ]
