(** Bolt Module Unit Tests - config errors, TLS mode names and the insecure-TLS opt-in *)

module B = Neo4j_bolt.Bolt

(* Test helpers *)
let tls_mode = Alcotest.testable
  (fun fmt v -> Format.fprintf fmt "%s" (B.tls_mode_to_string v))
  (=)

(* URI and environment parsing is tested in test_bolt_common; here only
   what the Lwt client adds: errors arrive as ConfigError. *)
let test_config_from_uri_tls () =
  match B.config_from_uri ~username:"neo4j" ~password:"secret" "bolt+s://db.example.com:7688" with
  | Error e -> Alcotest.fail (B.error_to_string e)
  | Ok config ->
    Alcotest.(check string) "host" "db.example.com" config.host;
    Alcotest.(check int) "port" 7688 config.port;
    Alcotest.(check string) "username" "neo4j" config.username;
    Alcotest.(check string) "password" "secret" config.password;
    Alcotest.(check tls_mode) "mode" B.TLS config.tls_mode

let test_config_from_uri_unknown_scheme () =
  match B.config_from_uri "neo4j+s://db.example.com:7687" with
  | Error (B.ConfigError _) -> ()
  | Error e -> Alcotest.failf "expected ConfigError, got %s" (B.error_to_string e)
  | Ok _ -> Alcotest.fail "neo4j+s:// was accepted"

(* TLS mode to string tests *)
let test_tls_mode_strings () =
  Alcotest.(check string) "plain" "plain" (B.tls_mode_to_string B.NoTLS);
  Alcotest.(check string) "tls" "tls" (B.tls_mode_to_string B.TLS);
  Alcotest.(check string) "self-signed" "tls-self-signed" (B.tls_mode_to_string B.TLSSelfSigned)

let with_env name value f =
  let original = Sys.getenv_opt name in
  (match value with
   | Some v -> Unix.putenv name v
   | None -> Unix.putenv name "");
  Fun.protect
    ~finally:(fun () ->
      match original with
      | Some v -> Unix.putenv name v
      | None -> Unix.putenv name "")
    f

let test_insecure_tls_opt_in_default_false () =
  with_env "ALLOW_INSECURE_TLS" None @@ fun () ->
  with_env "NEO4J_ALLOW_INSECURE_TLS" None @@ fun () ->
  Alcotest.(check bool) "default false" false (B.insecure_tls_opt_in_enabled ())

let test_insecure_tls_opt_in_primary_env () =
  with_env "ALLOW_INSECURE_TLS" (Some "1") @@ fun () ->
  with_env "NEO4J_ALLOW_INSECURE_TLS" None @@ fun () ->
  Alcotest.(check bool) "ALLOW_INSECURE_TLS=1" true (B.insecure_tls_opt_in_enabled ())

let test_insecure_tls_opt_in_legacy_env () =
  with_env "ALLOW_INSECURE_TLS" None @@ fun () ->
  with_env "NEO4J_ALLOW_INSECURE_TLS" (Some "true") @@ fun () ->
  Alcotest.(check bool) "NEO4J_ALLOW_INSECURE_TLS=true" true (B.insecure_tls_opt_in_enabled ())

(* Test suites *)
let () =
  Alcotest.run "Bolt" [
    "config", [
      ("config_from_uri TLS", `Quick, test_config_from_uri_tls);
      ("config_from_uri unknown scheme", `Quick, test_config_from_uri_unknown_scheme);
    ];
    "tls_mode", [
      ("mode strings", `Quick, test_tls_mode_strings);
    ];
    "security", [
      ("insecure tls opt-in default false", `Quick, test_insecure_tls_opt_in_default_false);
      ("insecure tls opt-in primary env", `Quick, test_insecure_tls_opt_in_primary_env);
      ("insecure tls opt-in legacy env", `Quick, test_insecure_tls_opt_in_legacy_env);
    ];
  ]
