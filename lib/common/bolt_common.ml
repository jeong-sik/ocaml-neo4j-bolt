(** Shared utility functions for Neo4j Bolt protocol clients.

    These functions are backend-agnostic (no Eio/Lwt dependency)
    and used by both [neo4j_bolt] (Lwt) and [neo4j_bolt_eio]. *)

(** Normalize a string to lowercase after trimming whitespace. *)
let normalize_lower s = String.lowercase_ascii (String.trim s)

(** Check whether the environment variable [name] is set to a truthy value.
    Recognises ["1"], ["true"], and ["yes"] (case-insensitive, trimmed). *)
let env_truthy name =
  match Sys.getenv_opt name with
  | Some v ->
    let v = normalize_lower v in
    v = "1" || v = "true" || v = "yes"
  | None -> false

(** Returns [true] when the user has explicitly opted in to insecure
    (self-signed / unverified) TLS by setting [ALLOW_INSECURE_TLS=1]
    or [NEO4J_ALLOW_INSECURE_TLS=1]. *)
let insecure_tls_opt_in_enabled () =
  env_truthy "ALLOW_INSECURE_TLS"
  || env_truthy "NEO4J_ALLOW_INSECURE_TLS"

(** How a connection protects its traffic, as the URI scheme asks. *)
type tls_mode =
  | NoTLS          (** [bolt://]: plain TCP *)
  | TLS            (** [bolt+s://], [bolts://]: TLS, server certificate
                       checked against the system CA certificates *)
  | TLSSelfSigned  (** [bolt+ssc://]: TLS, server certificate not checked *)

let tls_mode_to_string = function
  | NoTLS -> "plain"
  | TLS -> "tls"
  | TLSSelfSigned -> "tls-self-signed"

(** Connection settings shared by both clients. *)
type config = {
  host: string;
  port: int;
  username: string;
  password: string;
  timeout_s: float;
  tls_mode: tls_mode;
}

let default_port = 7687
let default_timeout_s = 30.0
let default_username = "neo4j"
let default_host = "localhost"

let supported_schemes = "bolt://, bolt+s://, bolts:// or bolt+ssc://"

(* The schemes this library can honour. Any other scheme is refused rather
   than read as plain TCP: a scheme the caller chose to ask for encryption
   (for example neo4j+s://) must never fall back to sending the password in
   cleartext. *)
let tls_mode_of_scheme = function
  | "bolt" -> Some NoTLS
  | "bolt+s" | "bolts" -> Some TLS
  | "bolt+ssc" -> Some TLSSelfSigned
  | _ -> None

let is_digit c = c >= '0' && c <= '9'

(** [parse_port s] is the TCP port written in decimal in [s]. *)
let parse_port s =
  let s = String.trim s in
  if s <> "" && String.for_all is_digit s then
    match int_of_string_opt s with
    | Some p when p >= 1 && p <= 65535 -> Ok p
    | _ -> Error (Printf.sprintf "port %s is outside 1-65535" s)
  else Error (Printf.sprintf "port %S is not a number" s)

(** [parse_uri uri] is the host, port and TLS mode of a Bolt URI such as
    ["bolt+s://db.example.com:7687"]. A missing port means 7687 and a
    trailing path is ignored. Error messages never repeat the URI, which may
    carry credentials. *)
let parse_uri uri =
  let uri = String.trim uri in
  let len = String.length uri in
  match String.index_opt uri ':' with
  | Some i when i + 2 < len && uri.[i + 1] = '/' && uri.[i + 2] = '/' ->
    let scheme = String.lowercase_ascii (String.sub uri 0 i) in
    (match tls_mode_of_scheme scheme with
     | None ->
       Error (Printf.sprintf "unsupported URI scheme %S: use %s" scheme supported_schemes)
     | Some tls_mode ->
       let rest = String.sub uri (i + 3) (len - i - 3) in
       let host_port =
         match String.index_opt rest '/' with
         | Some slash -> String.sub rest 0 slash
         | None -> rest
       in
       let host_and_port =
         if String.contains host_port '@' then
           (* user:password@host would end up in host names and error
              messages; credentials go in [username] and [password]. *)
           Error "credentials in the URI are not supported: pass the user name and password separately"
         else
         match String.rindex_opt host_port ':' with
         | None -> Ok (host_port, default_port)
         | Some colon ->
           let host = String.sub host_port 0 colon in
           let port = String.sub host_port (colon + 1) (String.length host_port - colon - 1) in
           Result.map (fun p -> (host, p)) (parse_port port)
       in
       (match host_and_port with
        | Error _ as e -> e
        | Ok ("", _) -> Error "the URI has no host"
        | Ok (host, port) -> Ok (host, port, tls_mode)))
  | _ -> Error (Printf.sprintf "the URI has no scheme: use %s" supported_schemes)

(** [config_from_uri uri] is a configuration for the server named by [uri]. *)
let config_from_uri ?(username = default_username) ?(password = "")
    ?(timeout_s = default_timeout_s) uri =
  Result.map
    (fun (host, port, tls_mode) -> { host; port; username; password; timeout_s; tls_mode })
    (parse_uri uri)

(** [config_from_lookup getenv] is the configuration that the [NEO4J_*]
    variables found by [getenv] describe. [NEO4J_URI] wins over
    [NEO4J_HOST] and [NEO4J_PORT]; a variable that is set but cannot be read
    is an error, never a default. *)
let config_from_lookup getenv =
  let ( let* ) = Result.bind in
  let username = Option.value ~default:default_username (getenv "NEO4J_USERNAME") in
  let password = Option.value ~default:"" (getenv "NEO4J_PASSWORD") in
  let* timeout_s =
    match getenv "NEO4J_TIMEOUT" with
    | None -> Ok default_timeout_s
    | Some t ->
      (match float_of_string_opt (String.trim t) with
       | Some f when Float.is_finite f && f > 0.0 -> Ok f
       | _ -> Error (Printf.sprintf "NEO4J_TIMEOUT %S is not a positive number of seconds" t))
  in
  match getenv "NEO4J_URI" with
  | Some uri ->
    Result.map_error (fun m -> "NEO4J_URI: " ^ m)
      (config_from_uri ~username ~password ~timeout_s uri)
  | None ->
    let host = Option.value ~default:default_host (getenv "NEO4J_HOST") in
    let* port =
      match getenv "NEO4J_PORT" with
      | None -> Ok default_port
      | Some p -> Result.map_error (fun m -> "NEO4J_PORT: " ^ m) (parse_port p)
    in
    Ok { host; port; username; password; timeout_s; tls_mode = NoTLS }

(** [config_from_env ()] reads the configuration from the process
    environment when it is called. *)
let config_from_env () = config_from_lookup Sys.getenv_opt
