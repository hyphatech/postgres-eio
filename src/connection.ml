(* Failures inside an exchange raise [Fail], caught where the exchange
   began and returned as a value; nothing escapes this module. A failure
   that desynchronises the stream (timeout, broken socket, malformed bytes,
   a raise from the caller's row function) closes the link. A server error
   does not, since the server marks where its reply ends. *)

module P = Protocol
module C = Conninfo

let src =
  Logs.Src.create "postgres-eio"
    ~doc:"Postgres: connections made, and the server's notices"

module Log = (val Logs.src_log src : Logs.LOG)

type reason =
  [ `Address
  | `Request
  | `Lookup
  | `Connect
  | `Certificate
  | `Tls
  | `Timeout
  | `Closed
  | `Unreadable
  | `Too_large ]

type error =
  [ `Server of Server_error.t
  | `Refused of string
  | `Lost of reason * string
  | `Unsent of reason * string
  | `Connection of [ `Closed ] ]

let error_to_string : [< error ] -> string = function
  | `Server e -> Server_error.to_string e
  | `Refused m | `Lost (_, m) | `Unsent (_, m) -> m
  | `Connection `Closed -> "the connection is closed, and nothing was sent"

(* What failed, as the driver acts on it: a timeout cancels the statement
   at the server, a broken handshake lets [prefer] try without TLS, a
   server's error keeps the link. The caller is told an [error]. *)
type failure =
  | Server of Server_error.t
  | Refused of string
  | Timeout
  | Broken of reason * string
      (** the socket or TLS failed, or the peer closed it *)
  | Protocol of string
  | Closed  (** the connection was closed before this was sent *)

let error_of_failure = function
  | Server e -> `Server e
  | Refused m -> `Refused m
  | Timeout -> `Lost (`Timeout, "the server did not answer within the timeout")
  | Broken (reason, m) -> `Lost (reason, m)
  | Protocol m -> `Lost (`Unreadable, "the server broke the protocol: " ^ m)
  | Closed -> `Connection `Closed

(* Connecting does no work a caller asked for, so a connection that failed
   to come up did nothing, and connecting again is safe. *)
let connect_error_of_failure = function
  | Timeout -> `Unsent (`Timeout, "no server answered within the timeout")
  | Broken (reason, m) -> `Unsent (reason, m)
  | Protocol m -> `Unsent (`Unreadable, "the server broke the protocol: " ^ m)
  | (Server _ | Refused _ | Closed) as f -> error_of_failure f

let failure_to_string f = error_to_string (error_of_failure f)

exception Fail of failure

let fail e = raise (Fail e)

type socket = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
type notification = { channel : string; payload : string; pid : int }

type statement = { name : string; mutable prepared : prepared }

and prepared =
  | Parsing  (** its Parse is sent and the answer not yet read *)
  | Described of Column.t array  (** parsed, and its result's columns known *)
  | Unparsed of failure  (** the server refused its Parse *)

(* Keyed by SQL text; past [capacity] the least recently used is closed. *)
type cache = {
  capacity : int;
  statements : (string, statement * int ref) Hashtbl.t;
  mutable uses : int;
  mutable named : int;
}

(* An exchange awaiting its answer. [read] reads to its ReadyForQuery;
   [lost] reports the link failed first. *)
type reply = { read : unit -> unit; lost : failure -> unit }

(* [flow] is [socket] or the TLS session over it. *)
type link = {
  socket : socket;
  flow : socket;
  reader : P.reader;
  buf : Cstruct.t;
  outgoing : Cstruct.t;
  secure : bool;
  (* For SCRAM channel binding. *)
  server_certificate : X509.Certificate.t option;
  address : Eio.Net.Sockaddr.stream;
  (* Queued bytes and their replies, then sent replies in answer order. *)
  out : Buffer.t;
  unsent : reply Queue.t;
  sent : reply Queue.t;
  cache : cache;
  mutable waiting : int;
  mutable moved : Mtime.t;
  mutable writing : bool;
}

let resolve net host ~port =
  match Eio.Net.getaddrinfo_stream net host ~service:(string_of_int port) with
  | addresses -> Ok addresses
  | exception (Eio.Io _ as ex) -> Error (Printexc.to_string ex)

(* One fiber on its switch's domain reads lookups from any domain, and runs
   each in a daemon of its own, so a caller abandons its wait at its
   deadline and the lookup ends in the background. Requests are added
   under [lock] and the end of the stream after them, so every request the
   fiber is given is answered before it stops. *)
module Resolver = struct
  type request = {
    host : string;
    port : int;
    answer : (Eio.Net.Sockaddr.stream list, string) result Eio.Promise.u;
  }

  type t = {
    requests : request option Eio.Stream.t;
    lock : Mutex.t;
    mutable closed : bool;
  }

  let create ~sw ~net =
    let net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
    let t =
      {
        requests = Eio.Stream.create max_int;
        lock = Mutex.create ();
        closed = false;
      }
    in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        let rec serve () =
          match Eio.Stream.take t.requests with
          | None -> `Stop_daemon
          | Some { host; port; answer } ->
              Eio.Fiber.fork_daemon ~sw (fun () ->
                  Eio.Promise.resolve answer (resolve net host ~port);
                  `Stop_daemon);
              serve ()
        in
        serve ());
    t

  (* [None] once closed. *)
  let ask t host ~port =
    Mutex.protect t.lock (fun () ->
        if t.closed then None
        else begin
          let answer, resolved = Eio.Promise.create () in
          Eio.Stream.add t.requests (Some { host; port; answer = resolved });
          Some answer
        end)

  let close t =
    Mutex.protect t.lock (fun () ->
        if not t.closed then begin
          t.closed <- true;
          Eio.Stream.add t.requests None
        end)
end

(* Where the link went, so a cancel request can reach the same server. *)
type reached = {
  endpoint : C.endpoint;
  address : Eio.Net.Sockaddr.stream;
  secure : bool;
}

type t = {
  sw : Eio.Switch.t;
  (* The domain that made the connection, whose switch [sw] is. *)
  home : Domain.id;
  resolver : Resolver.t option;
  net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
  clock : Eio.Time.Mono.ty Eio.Resource.t;
  conninfo : C.t;
  tls : Tls.Config.client option;
  parameters : (string * string) list;
  statement_cache : int;
  mutable timeout : Mtime.Span.t option;
  mutable link : link option;
  mutable status : P.transaction_status;
  mutable pid : int;
  mutable key : string;
  mutable protocol_minor : int;
  mutable settings : (string * string) list;
  mutable reached : reached option;
  (* Only a listener keeps notifications; others drop them. *)
  heard : notification Queue.t option;
}

(* Bytes *)

(* A timeout for work outside a link's own timer: connecting, cancel
   requests, the Terminate. *)
let bounded ~clock timeout f =
  let timeout =
    match timeout with
    | Some span -> Eio.Time.Timeout.v clock span
    | None -> Eio.Time.Timeout.none
  in
  match Eio.Time.Timeout.run_exn timeout f with
  | v -> v
  | exception Eio.Time.Timeout -> fail Timeout

(* [reason] is what a socket that fails or ends under [f] means there. *)
let guard ?(reason = `Closed) f =
  match f () with
  | v -> v
  | exception End_of_file ->
      fail (Broken (reason, "the server closed the connection"))
  | exception (Eio.Io _ as ex) -> fail (Broken (reason, Printexc.to_string ex))
  | exception (Tls_eio.Tls_failure (`Error (`AuthenticationFailure _)) as ex) ->
      fail (Broken (`Certificate, Printexc.to_string ex))
  | exception ((Tls_eio.Tls_alert _ | Tls_eio.Tls_failure _) as ex) ->
      fail (Broken (`Tls, Printexc.to_string ex))

let encode m = match P.encode m with Ok s -> s | Error e -> fail (Refused e)
let now t = Eio.Time.Mono.now t.clock

(* The wait until [deadline]: Mtime.span is the distance either way, and a
   deadline already passed is no wait at all. *)
let until ~now deadline =
  if Mtime.is_later deadline ~than:now then Mtime.span now deadline
  else Mtime.Span.zero

(* Counted as waiting on the server; each byte moved is progress. *)
let waited t link f =
  if link.waiting = 0 then link.moved <- now t;
  link.waiting <- link.waiting + 1;
  let v = guard f in
  link.waiting <- link.waiting - 1;
  link.moved <- now t;
  v

(* Written in pieces so a slow but live server counts as progress. *)
let piece = 65536

(* Larger than one TLS read can return (16 KiB record + 4 KiB), so no
   plaintext is left buffered inside tls-eio, invisible to a listener waiting
   on socket readiness. *)
let read_size = 65536

let write t link bytes =
  let n = String.length bytes in
  link.writing <- true;
  let rec go off =
    if off < n then begin
      let len = Int.min piece (n - off) in
      Cstruct.blit_from_string bytes off link.outgoing 0 len;
      waited t link (fun () ->
          Eio.Flow.write link.flow [ Cstruct.sub link.outgoing 0 len ]);
      go (off + len)
    end
  in
  go 0;
  link.writing <- false

let send t link m = write t link (encode m)

(* [awaited] false: a read nobody waits on yet (a COPY's answer while its
   data is still being sent), so it is not counted as waiting. *)
let receive ~awaited t link =
  let n =
    if awaited then
      waited t link (fun () -> Eio.Flow.single_read link.flow link.buf)
    else
      let n = guard (fun () -> Eio.Flow.single_read link.flow link.buf) in
      link.moved <- now t;
      n
  in
  P.feed link.reader (Cstruct.sub link.buf 0 n)

let rec next ~awaited t link =
  match P.next link.reader with
  | Error m -> fail (Protocol m)
  | Ok (Some m) -> m
  | Ok None ->
      receive ~awaited t link;
      next ~awaited t link

(* 54.2.7: notices, parameter changes and notifications may arrive between
   any two messages. *)
let notice fields =
  let e = Server_error.of_fields fields in
  match Server_error.severity e with
  | Server_error.Warning ->
      Log.warn (fun m -> m "%s" (Server_error.to_string e))
  | Server_error.Notice | Server_error.Info ->
      Log.info (fun m -> m "%s" (Server_error.to_string e))
  | Server_error.Error | Server_error.Fatal | Server_error.Panic
  | Server_error.Debug | Server_error.Log | Server_error.Other _ ->
      Log.debug (fun m -> m "%s" (Server_error.to_string e))

let asynchronous t = function
  | P.Notice_response fields ->
      notice fields;
      true
  | P.Parameter_status { name; value } ->
      t.settings <- (name, value) :: List.remove_assoc name t.settings;
      true
  | P.Notification_response { pid; channel; payload } ->
      Option.iter (Queue.add { channel; payload; pid }) t.heard;
      true
  | _ -> false

let rec message ?(awaited = true) t link =
  let m = next ~awaited t link in
  if asynchronous t m then message ~awaited t link else m

let name_of = function
  | P.Authentication _ -> "an Authentication message"
  | P.Backend_key_data _ -> "a BackendKeyData"
  | P.Parameter_status _ -> "a ParameterStatus"
  | P.Ready_for_query _ -> "a ReadyForQuery"
  | P.Row_description _ -> "a RowDescription"
  | P.Data_row _ -> "a DataRow"
  | P.Command_complete _ -> "a CommandComplete"
  | P.Empty_query_response -> "an EmptyQueryResponse"
  | P.Error_response _ -> "an ErrorResponse"
  | P.Notice_response _ -> "a NoticeResponse"
  | P.Notification_response _ -> "a NotificationResponse"
  | P.Parse_complete -> "a ParseComplete"
  | P.Bind_complete -> "a BindComplete"
  | P.Close_complete -> "a CloseComplete"
  | P.No_data -> "a NoData"
  | P.Portal_suspended -> "a PortalSuspended"
  | P.Parameter_description _ -> "a ParameterDescription"
  | P.Copy_in_response _ -> "a CopyInResponse"
  | P.Copy_out_response _ -> "a CopyOutResponse"
  | P.Copy_both_response _ -> "a CopyBothResponse"
  | P.Copy_data _ -> "a CopyData"
  | P.Copy_done -> "a CopyDone"
  | P.Function_call_response _ -> "a FunctionCallResponse"
  | P.Negotiate_protocol_version _ -> "a NegotiateProtocolVersion"

let out_of_turn section m when_ =
  fail (Protocol (Printf.sprintf "%s: %s %s" section (name_of m) when_))

(* The timer runs beside each exchange, in the exchanging fiber's domain:
   a connection may be used from a domain other than the one that made it,
   and Eio cancels a fiber, or forks one onto a switch, only from the
   switch's own domain. That costs a fiber per exchange, about 5 us of CPU
   a round trip. It sleeps until the timeout would expire since the last
   byte moved, and fails the exchange if none has. Time is only counted
   while waiting on the server, never during the caller's row function. *)
let exchange t link f =
  match t.timeout with
  | None -> f ()
  | Some span ->
      let rec timer () =
        let from = if link.waiting > 0 then link.moved else now t in
        Eio.Time.Mono.sleep_until t.clock
          (Option.value (Mtime.add_span from span) ~default:Mtime.max_stamp);
        if
          link.waiting > 0
          && Mtime.Span.compare (Mtime.span link.moved (now t)) span >= 0
        then fail Timeout
        else timer ()
      in
      Eio.Fiber.first f timer

(* TLS *)

let read_file what file =
  match In_channel.with_open_bin file In_channel.input_all with
  | contents -> contents
  | exception Sys_error m ->
      fail (Refused (Printf.sprintf "%s cannot be read: %s" what m))

(* Built once per connection: loading the system CAs takes milliseconds.
   ALPN "postgresql" is required for direct TLS and harmless otherwise. *)
let tls_config (c : C.t) =
  let trusted () =
    match c.ssl_root_cert with
    | None -> Ca_certs.authenticator ()
    | Some file ->
        Result.map
          (fun cas ->
            X509.Authenticator.chain_of_trust
              ~time:(fun () ->
                Some
                  ((Ptime_clock.now
                   [@litany.allow
                     "restricted-dependency: a certificate is valid at an \
                      instant of the system's clock, and connect is given a \
                      monotonic clock alone"])
                     ()))
              cas)
          (X509.Certificate.decode_pem_multiple (read_file "sslrootcert" file))
  in
  let authenticator =
    match c.ssl_mode with
    | None | Some (C.Disable | C.Allow | C.Prefer | C.Require) ->
        Ok (fun ?ip:_ ~host:_ _ -> Ok None)
    | Some C.Verify_ca ->
        (* verify-ca: the chain only, not the name. *)
        Result.map
          (fun a ?ip:_ ~host:_ chain -> a ?ip:None ~host:None chain)
          (trusted ())
    | Some C.Verify_full -> trusted ()
  in
  let certificates =
    match (c.ssl_cert, c.ssl_key) with
    | None, None -> `None
    | Some cert, Some key -> (
        match
          ( X509.Certificate.decode_pem_multiple (read_file "sslcert" cert),
            X509.Private_key.decode_pem (read_file "sslkey" key) )
        with
        | Ok chain, Ok key -> `Single (chain, key)
        | Error (`Msg m), _ ->
            fail (Refused ("sslcert is not a PEM certificate chain: " ^ m))
        | _, Error (`Msg m) ->
            fail
              (Refused
                 ("sslkey is not a PEM key this driver opens -- an encrypted \
                   one it does not: " ^ m)))
    | Some _, None | None, Some _ ->
        fail
          (Refused
             "sslcert and sslkey come together: a certificate is sent with its \
              key")
  in
  match authenticator with
  | Error (`Msg m) -> fail (Refused ("no certificate authority to trust: " ^ m))
  | Ok authenticator -> (
      match
        Tls.Config.client ~authenticator ~certificates
          ~alpn_protocols:[ "postgresql" ] ()
      with
      | Ok config -> config
      | Error (`Msg m) -> fail (Refused ("TLS cannot be configured: " ^ m)))

(* Only verify-full checks the name, so only there is an unusable name an
   error. Elsewhere SNI is still sent when valid, since some hosts route by
   it, and omitted when not (e.g. a compose service called [db]). *)
let identity (mode : C.ssl_mode) host =
  match Ipaddr.of_string host with
  | Ok ip -> (None, Some ip)
  | Error _ -> (
      match
        (Result.bind (Domain_name.of_string host) Domain_name.host, mode)
      with
      | Ok name, _ -> (Some name, None)
      | Error (`Msg _), C.Verify_full ->
          fail (Refused (Printf.sprintf "%S is not a name TLS can check" host))
      | ( Error (`Msg _),
          (C.Disable | C.Allow | C.Prefer | C.Require | C.Verify_ca) ) ->
          (None, None))

(* Returns the session and the server's certificate for channel binding.
   Direct TLS requires ALPN "postgresql", or any TLS server would do. *)
let handshake config (endpoint : C.endpoint) socket ~direct =
  let host, ip =
    match endpoint.host with
    | C.Tcp h -> identity endpoint.ssl_mode h
    | C.Unix_socket _ -> (None, None)
  in
  let flow =
    guard ~reason:`Tls (fun () ->
        Tls_eio.client_of_flow config ?host ?ip socket)
  in
  let epoch = Tls_eio.epoch flow in
  (match epoch with
  | Ok (e : Tls.Core.epoch_data)
    when direct
         && not (Option.equal String.equal e.alpn_protocol (Some "postgresql"))
    ->
      fail
        (Refused
           "the server did not agree to postgresql by ALPN on a direct TLS \
            handshake, so it is not taken for Postgres")
  | Ok _ | Error () -> ());
  let certificate =
    match epoch with
    | Ok { peer_certificate = Some c; _ } -> Some c
    | Ok { received_certificates = c :: _; _ } -> Some c
    | Ok _ | Error () -> None
  in
  ((flow :> socket), certificate)

type offer =
  | Encrypted of socket * X509.Certificate.t option
  | Declined
  | Errored

(* 54.2.10: read exactly one byte before the handshake, so bytes injected
   after it reach TLS and are refused (CVE-2021-23222). An ErrorResponse
   here is unauthenticated, so its text is not shown. *)
let negotiate config endpoint (socket : socket) =
  guard (fun () -> Eio.Flow.copy_string (encode P.Ssl_request) socket);
  let one = Cstruct.create 1 in
  let n = guard (fun () -> Eio.Flow.single_read socket one) in
  match (n, Cstruct.get_char one 0) with
  | 1, 'S' ->
      let flow, certificate = handshake config endpoint socket ~direct:false in
      Encrypted (flow, certificate)
  | 1, 'N' -> Declined
  | 1, 'E' -> Errored
  | _, c ->
      fail
        (Protocol
           (Printf.sprintf
              "54.2.10 SSL Session Encryption: %C in answer to an SSLRequest, \
               not S or N"
              c))

(* Startup and sign-in *)

let password t (endpoint : C.endpoint) =
  match (t.conninfo.password, endpoint.password) with
  | Some p, _ | None, Some p -> p
  | None, None ->
      fail
        (Refused
           "the server asks for a password and the connection string gives none")

(* 24 base64 characters, as libpq's SCRAM_RAW_NONCE_LEN. *)
let nonce_bytes = 18

let scram t link endpoint ~binding ~mechanism =
  let nonce = Base64.encode_string (Mirage_crypto_rng.generate nonce_bytes) in
  let exchange, first =
    Auth.client_first ~binding ~password:(password t endpoint) ~nonce ()
  in
  send t link (P.Sasl_initial_response { mechanism; data = first });
  match message t link with
  | P.Authentication (P.Sasl_continue server_first) -> (
      match Auth.client_final exchange server_first with
      | Error m -> fail (Refused m)
      | Ok (proven, final) -> (
          send t link (P.Sasl_response final);
          match message t link with
          | P.Authentication (P.Sasl_final server_final) -> (
              match Auth.verify proven server_final with
              | Ok () -> ()
              | Error m -> fail (Refused m))
          | P.Error_response f -> fail (Server (Server_error.of_fields f))
          | m ->
              out_of_turn "54.3.1 SCRAM-SHA-256" m
                "where AuthenticationSASLFinal was due"))
  | P.Error_response f -> fail (Server (Server_error.of_fields f))
  | m ->
      out_of_turn "54.3.1 SCRAM-SHA-256" m
        "where AuthenticationSASLContinue was due"

(* 54.2.1: the minor version a StartupMessage asks for. *)
let protocol_minor = function C.V3_0 -> 0 | C.V3_2 -> 2

(* 54.2.1: the server may downgrade the minor version, down to the
   connection string's minimum. *)
let negotiated t newest_minor =
  let least = protocol_minor t.conninfo.min_protocol_version in
  if newest_minor < least then
    fail
      (Refused
         (Printf.sprintf
            "the server speaks protocol 3.%d, below min_protocol_version 3.%d"
            newest_minor least));
  t.protocol_minor <- newest_minor

(* Checked against require_auth and channel binding at AuthenticationOk. *)
type signed = Not_yet | By_password | By_md5 | By_scram of { bound : bool }

(* 54.2.1: each request is checked before answering: require_auth,
   required channel binding, and no cleartext password without TLS. *)
let rec authenticate t link endpoint ~signed =
  let c = t.conninfo in
  let allowed = c.require_auth in
  let binding_required =
    match c.channel_binding with
    | C.Binding_required -> true
    | C.Binding_disabled | C.Binding_preferred -> false
  in
  let refuse m = fail (Refused m) in
  match message t link with
  | P.Authentication P.Accepted -> (
      match signed with
      | Not_yet when not allowed.none ->
          refuse
            "the server signed the client in without asking for anything, \
             which require_auth does not allow"
      | By_scram { bound = true } -> ()
      | Not_yet | By_password | By_md5 | By_scram { bound = false } ->
          if binding_required then
            refuse
              "channel binding is required, and the server signed the client \
               in without it")
  | P.Authentication P.Cleartext_password ->
      if not allowed.password then
        refuse
          "the server asks for a cleartext password, which require_auth does \
           not allow, and it is not sent";
      if binding_required then
        refuse
          "channel binding is required, and the server asks for a password \
           without it; it is not sent";
      if not link.secure then
        refuse
          "the server asks for the password in cleartext on a connection that \
           is not encrypted, and it is not sent";
      send t link (P.Password (password t endpoint));
      authenticate t link endpoint ~signed:By_password
  | P.Authentication (P.Md5_password salt) ->
      if not allowed.md5 then
        refuse
          "the server asks for MD5, which require_auth does not allow, and \
           nothing is sent";
      if binding_required then
        refuse
          "channel binding is required, and the server asks for MD5 without \
           it; nothing is sent";
      send t link
        (P.Password
           (Auth.md5 ~user:c.user ~password:(password t endpoint) ~salt));
      authenticate t link endpoint ~signed:By_md5
  | P.Authentication (P.Sasl mechanisms) ->
      if not allowed.scram_sha_256 then
        refuse
          "the server asks for SCRAM-SHA-256, which require_auth does not \
           allow, and nothing is sent";
      let offered m = List.exists (String.equal m) mechanisms in
      let data =
        if link.secure then
          Option.bind link.server_certificate Auth.tls_server_end_point
        else None
      in

      let binding, mechanism =
        match (c.channel_binding, offered Auth.mechanism_plus, data) with
        | (C.Binding_preferred | C.Binding_required), true, Some d ->
            (Auth.Bound d, Auth.mechanism_plus)
        | C.Binding_required, _, _ ->
            refuse
              (if not link.secure then
                 "channel binding is required, and the connection is not over \
                  TLS"
               else if not (offered Auth.mechanism_plus) then
                 "channel binding is required, and the server does not offer it"
               else
                 "channel binding is required, and the server's certificate \
                  names no hash to bind to")
        | C.Binding_preferred, false, Some _ ->
            (Auth.Not_offered, Auth.mechanism)
        | C.Binding_preferred, _, _ | C.Binding_disabled, _, _ ->
            (Auth.Unsupported, Auth.mechanism)
      in
      if not (offered mechanism) then
        refuse
          (Printf.sprintf
             "the server offers %s, and this driver signs in only with %s"
             (String.concat ", " mechanisms)
             Auth.mechanism);
      scram t link endpoint ~binding ~mechanism;
      authenticate t link endpoint
        ~signed:
          (By_scram
             {
               bound =
                 (match binding with
                 | Auth.Bound _ -> true
                 | Auth.Unsupported | Auth.Not_offered -> false);
             })
  | P.Authentication (P.Kerberos_v5 | P.Gss | P.Sspi) ->
      refuse
        "the server asks for Kerberos, GSSAPI or SSPI, which this driver does \
         not speak"
  | P.Negotiate_protocol_version { newest_minor; _ } ->
      negotiated t newest_minor;
      authenticate t link endpoint ~signed
  | P.Error_response f -> fail (Server (Server_error.of_fields f))
  | m ->
      out_of_turn "54.2.1 Start-up" m "before the server accepted the sign-in"

let rec ready t link =
  match message t link with
  | P.Backend_key_data { pid; key } ->
      t.pid <- pid;
      t.key <- key;
      ready t link
  | P.Ready_for_query s -> t.status <- s
  | P.Negotiate_protocol_version { newest_minor; _ } ->
      negotiated t newest_minor;
      ready t link
  | P.Error_response f -> fail (Server (Server_error.of_fields f))
  | m -> out_of_turn "54.2.1 Start-up" m "before ReadyForQuery"

(* The settings the text decoders read by ({!Text}, {!Value}), sent at
   every start-up over a database's or a role's own: text in UTF-8, dates
   as ISO 8601 writes them, intervals as [IntervalStyle=postgres] does, and
   a float to the digits that read back as it. *)
let decoded_by =
  [
    ("client_encoding", "UTF8");
    ("DateStyle", "ISO");
    ("IntervalStyle", "postgres");
    ("extra_float_digits", "3");
  ]

(* A setting's name, and each of these values, reads alike in any case. *)
let same a b =
  String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

(* Postgres names an encoding ignoring case and all but its letters and
   digits, and reads Unicode as UTF8 (pg_char_to_encoding), so UTF-8 and
   utf8 are one encoding. *)
let encoding name =
  let kept =
    String.of_seq
      (Seq.filter
         (function 'a' .. 'z' | '0' .. '9' -> true | _ -> false)
         (String.to_seq (String.lowercase_ascii name)))
  in
  if String.equal kept "unicode" then "utf8" else kept

let reads_alike setting a b =
  if same setting "client_encoding" then String.equal (encoding a) (encoding b)
  else same a b

(* The caller's value is not quoted: a driver error holds no setting's. *)
let keep_the_decoders settings =
  let changed (name, value) =
    List.find_opt
      (fun (ours, needed) ->
        same name ours && not (reads_alike ours value needed))
      decoded_by
  in
  match List.find_map changed settings with
  | None -> ()
  | Some (ours, needed) ->
      fail
        (Refused
           (Printf.sprintf
              "%s is given a value other than %s, which would have the driver \
               misread what the server sends: it sets %s=%s on every \
               connection itself, so leave the setting out"
              ours needed ours needed))

(* The caller's parameters override the connection string's, and the
   decoders' settings are added where neither names them. *)
let start t link endpoint =
  let c = t.conninfo in
  t.protocol_minor <- protocol_minor c.max_protocol_version;
  let given =
    List.filter (fun (k, _) -> not (List.mem_assoc k t.parameters)) c.options
    @ t.parameters
  in
  let settings =
    List.filter
      (fun (ours, _) -> not (List.exists (fun (k, _) -> same k ours) given))
      decoded_by
    @ given
  in
  send t link
    (P.Startup
       {
         minor = t.protocol_minor;
         parameters =
           ("user", c.user) :: ("database", c.database)
           :: Option.fold ~none:[]
                ~some:(fun a -> [ ("application_name", a) ])
                c.application_name
           @ settings;
       });
  authenticate t link endpoint ~signed:Not_yet;
  ready t link

(* Hosts, addresses and sockets *)

(* eio_posix looks a name up in a system thread no cancellation reaches, so
   a deadline would wait for a slow resolver to finish. The lookup runs in a
   daemon fiber, the resolver's or one on the connection's switch, which
   outlives the wait: the deadline abandons the wait, and the lookup ends in
   the background. Eio forks onto a switch only from its own domain, so
   without a resolver, on another domain, the lookup is waited for where it
   runs. *)
let lookup t host ~port =
  match Option.bind t.resolver (fun r -> Resolver.ask r host ~port) with
  | Some answer -> Eio.Promise.await answer
  | None when Int.equal (Domain.self () :> int) (t.home :> int) ->
      let answer, resolved = Eio.Promise.create () in
      Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
          Eio.Promise.resolve resolved (resolve t.net host ~port);
          `Stop_daemon);
      Eio.Promise.await answer
  | None -> resolve t.net host ~port

let addresses t (endpoint : C.endpoint) =
  match (endpoint.host, endpoint.address) with
  | C.Unix_socket dir, _ ->
      [
        `Unix (Filename.concat dir (Printf.sprintf ".s.PGSQL.%d" endpoint.port));
      ]
  | C.Tcp _, Some ip ->
      let raw =
        match ip with
        | Ipaddr.V4 a -> Ipaddr.V4.to_octets a
        | Ipaddr.V6 a -> Ipaddr.V6.to_octets a
      in
      [ `Tcp (Eio.Net.Ipaddr.of_raw raw, endpoint.port) ]
  | C.Tcp host, None -> (
      match lookup t host ~port:endpoint.port with
      | Error m -> fail (Broken (`Lookup, m))
      | Ok [] ->
          fail (Broken (`Lookup, Printf.sprintf "no address for %s" host))
      | Ok addresses -> addresses)

let close_quietly (socket : socket) =
  try Eio.Resource.close socket with Eio.Io _ -> ()

(* Detects a peer that vanished without closing, which an idle connection
   would never notice. Probe timing is the OS default: no portable way to
   set it. *)
let keep_alive (socket : socket) =
  match Eio_unix.Resource.fd_opt socket with
  | None -> ()
  | Some fd -> (
      try
        Eio_unix.Fd.use_exn "keepalive" fd (fun fd ->
            Unix.setsockopt fd Unix.SO_KEEPALIVE true)
      with Unix.Unix_error (e, _, _) ->
        fail
          (Broken
             (`Connect, "TCP keepalive cannot be set: " ^ Unix.error_message e))
      )

(* Not [Eio.Net.connect], which attaches the socket to the switch before
   connecting and leaks a descriptor per refused address until the switch
   ends. Raises the same [Eio.Io] it would. *)
let connect_socket ~sw address =
  let addr = Eio_unix.Net.sockaddr_to_unix address in
  let as_eio = function
    | Unix.Unix_error (code, name, arg) -> Eio_unix.Err.v code name arg
    | ex -> ex
  in
  let connect fd =
    Unix.set_nonblock fd;
    match Unix.connect fd addr with
    | () -> ()
    | exception
        Unix.Unix_error ((EINPROGRESS | EINTR | EAGAIN | EWOULDBLOCK), _, _)
      -> (
        Eio_unix.await_writable fd;
        match Unix.getsockopt_error fd with
        | None -> ()
        | Some code -> raise (Unix.Unix_error (code, "connect", "")))
  in
  match
    Unix.socket ~cloexec:true (Unix.domain_of_sockaddr addr) Unix.SOCK_STREAM 0
  with
  | exception ex -> raise (as_eio ex)
  | fd -> (
      match connect fd with
      | () -> Eio_unix.Net.import_socket_stream ~sw ~close_unix:true fd
      | exception ex ->
          (try Unix.close fd with Unix.Unix_error _ -> ());
          raise (as_eio ex))

let open_socket t address =
  let socket =
    (guard ~reason:`Connect (fun () -> connect_socket ~sw:t.sw address)
      :> socket)
  in
  (match address with
  | `Tcp _ when t.conninfo.keepalives -> (
      try keep_alive socket
      with ex ->
        let backtrace = Printexc.get_raw_backtrace () in
        close_quietly socket;
        Printexc.raise_with_backtrace ex backtrace)
  | `Tcp _ | `Unix _ -> ());
  socket

type tls = Plain | If_offered | Required

let not_offered t =
  match t.conninfo.ssl_mode with
  | Some mode ->
      Printf.sprintf "the server does not offer TLS, which sslmode=%s asks for"
        (C.ssl_mode_to_string mode)
  | None ->
      "the server does not offer TLS, which a host on another machine needs \
       unless the connection string says otherwise: sslmode=disable, or \
       prefer, connects without it"

(* [prefer] retries without TLS when the server refused TLS, the handshake
   failed, or sign-in failed inside it, as libpq does. *)
exception Again_without_tls

(* Unix sockets never use TLS, as in libpq. *)
let attempt t endpoint address ~tls =
  let socket = open_socket t address in
  let without_tls_if_preferred e =
    match tls with
    | If_offered -> raise Again_without_tls
    | Plain | Required -> fail e
  in
  match
    let flow, secure, server_certificate =
      match ((endpoint : C.endpoint).host, tls, t.tls) with
      | C.Unix_socket _, _, _ | C.Tcp _, Plain, _ | C.Tcp _, _, None ->
          (socket, false, None)
      | C.Tcp _, (If_offered | Required), Some config -> (
          match t.conninfo.ssl_negotiation with
          | C.Direct ->
              let flow, certificate =
                handshake config endpoint socket ~direct:true
              in
              (flow, true, certificate)
          | C.Postgres -> (
              match negotiate config endpoint socket with
              | Encrypted (flow, certificate) -> (flow, true, certificate)
              | exception Fail (Broken _ as e) -> without_tls_if_preferred e
              | Declined -> (
                  match tls with
                  | If_offered -> (socket, false, None)
                  | Plain | Required -> fail (Refused (not_offered t)))
              | Errored ->
                  without_tls_if_preferred
                    (Refused
                       "the server answered the request for TLS with an error, \
                        which is not shown because the server is not yet \
                        proven")))
    in
    let link =
      {
        socket;
        flow;
        reader = P.reader ();
        buf = Cstruct.create read_size;
        outgoing = Cstruct.create piece;
        secure;
        server_certificate;
        address;
        out = Buffer.create 256;
        unsent = Queue.create ();
        sent = Queue.create ();
        cache =
          {
            capacity = t.statement_cache;
            statements = Hashtbl.create (Int.min t.statement_cache 64);
            uses = 0;
            named = 0;
          };
        waiting = 0;
        moved = now t;
        writing = false;
      }
    in
    t.settings <- [];
    (match start t link endpoint with
    | () -> ()
    | exception Fail (Server _ as e) when secure -> without_tls_if_preferred e);
    link
  with
  | link -> link
  | exception ex ->
      let backtrace = Printexc.get_raw_backtrace () in
      close_quietly socket;
      Printexc.raise_with_backtrace ex backtrace

let connect_address t (endpoint : C.endpoint) address =
  match endpoint.ssl_mode with
  | C.Disable -> attempt t endpoint address ~tls:Plain
  | C.Allow -> (
      match attempt t endpoint address ~tls:Plain with
      | link -> link
      | exception Fail (Server _) -> attempt t endpoint address ~tls:Required)
  | C.Prefer -> (
      match attempt t endpoint address ~tls:If_offered with
      | link -> link
      | exception Again_without_tls -> attempt t endpoint address ~tls:Plain)
  | C.Require | C.Verify_ca | C.Verify_full ->
      attempt t endpoint address ~tls:Required

(* From the parameters Postgres 14+ reports at startup, so no query. *)
let suits t (wanted : C.session_attrs) =
  let on name =
    match List.assoc_opt name t.settings with
    | Some "on" -> Some true
    | Some "off" -> Some false
    | Some _ | None -> None
  in
  match wanted with
  | C.Any | C.Prefer_standby -> Ok true
  | C.Read_write | C.Read_only | C.Primary | C.Standby -> (
      match (on "in_hot_standby", on "default_transaction_read_only") with
      | Some standby, Some read_only ->
          Ok
            (match wanted with
            | C.Read_write -> (not standby) && not read_only
            | C.Read_only -> standby || read_only
            | C.Primary -> not standby
            | C.Standby | C.Any | C.Prefer_standby -> standby)
      | _ ->
          Error
            (Refused
               "the server does not say whether it is a standby, as Postgres \
                14 and later do"))

(* A generator seeded for each shuffle: the stdlib's global one starts
   from a fixed seed in every process, which would send every client to the
   same host first, and it is the application's. *)
let shuffled t l =
  match t.conninfo.load_balance_hosts with
  | C.In_order -> l
  | C.Random ->
      let random = Random.State.make_self_init () in
      List.map snd
        (List.sort
           (fun (a, _) (b, _) -> Int.compare a b)
           (List.map (fun x -> (Random.State.bits random, x)) l))

let session_attrs_name = function
  | C.Any -> "any"
  | C.Read_write -> "read-write"
  | C.Read_only -> "read-only"
  | C.Primary -> "primary"
  | C.Standby -> "standby"
  | C.Prefer_standby -> "prefer-standby"

(* Tries each address of each host until one matches target_session_attrs,
   each attempt bounded by connect_timeout as in libpq. [prefer-standby]
   falls back to any host. *)
let establish t =
  let c = t.conninfo in
  let bound =
    match c.connect_timeout with
    | Some span when not (Mtime.Span.equal span Mtime.Span.zero) -> Some span
    | Some _ | None -> t.timeout
  in
  let terminate link =
    (try guard (fun () -> Eio.Flow.copy_string (encode P.Terminate) link.flow)
     with Fail _ -> ());
    close_quietly link.socket
  in
  let wrong_kind wanted =
    Refused
      (Printf.sprintf "no host is what target_session_attrs=%s asks for"
         (session_attrs_name wanted))
  in
  let search wanted =
    let rec hosts last = function
      | [] -> Error last
      | endpoint :: rest -> (
          match
            bounded ~clock:t.clock bound (fun () -> addresses t endpoint)
          with
          | exception Fail e -> hosts (Some e) rest
          | found -> each endpoint rest last (shuffled t found))
    and each endpoint rest last = function
      | [] -> hosts last rest
      | address :: more -> (
          match
            bounded ~clock:t.clock bound (fun () ->
                connect_address t endpoint address)
          with
          | exception Fail e ->
              Log.debug (fun m ->
                  m "no connection at %a: %s" Eio.Net.Sockaddr.pp address
                    (failure_to_string e));
              each endpoint rest (Some e) more
          | link -> (
              match suits t wanted with
              | Ok true -> Ok (endpoint, link)
              | Ok false ->
                  terminate link;
                  each endpoint rest (Some (wrong_kind wanted)) more
              | Error e ->
                  terminate link;
                  each endpoint rest (Some e) more))
    in
    hosts None (shuffled t c.hosts)
  in
  let found =
    match c.target_session_attrs with
    | C.Prefer_standby -> (
        match search C.Standby with
        | Ok found -> Ok found
        | Error _ -> search C.Any)
    | wanted -> search wanted
  in
  match found with
  | Ok (endpoint, link) ->
      t.reached <-
        Some { endpoint; address = link.address; secure = link.secure };
      Log.debug (fun m ->
          m "connected to %a%s" Eio.Net.Sockaddr.pp link.address
            (if link.secure then " over TLS" else ""));
      link
  | Error last ->
      fail
        (Option.value last
           ~default:(Broken (`Address, "no address to connect to")))

let open_connection ~sw ~net ~clock ~resolver ~parameters ~timeout
    ~statement_cache ~heard conninfo =
  (* TLS and the SCRAM nonce fail at runtime without a seeded RNG. One the
     application set is its choice, and stays. *)
  (match Mirage_crypto_rng.default_generator () with
  | _ -> ()
  | exception Mirage_crypto_rng.No_default_generator ->
      Mirage_crypto_rng_unix.use_default ());
  match
    keep_the_decoders ((conninfo : C.t).options @ parameters);
    match conninfo.ssl_mode with
    | Some C.Disable -> None
    | None | Some (C.Allow | C.Prefer | C.Require | C.Verify_ca | C.Verify_full)
      ->
        Some (tls_config conninfo)
  with
  | exception Fail f -> Error (connect_error_of_failure f)
  | tls -> (
      let t =
        {
          sw;
          home = Domain.self ();
          resolver;
          net :> [ `Generic ] Eio.Net.ty Eio.Resource.t;
          clock :> Eio.Time.Mono.ty Eio.Resource.t;
          conninfo;
          tls;
          parameters;
          statement_cache = Int.max 0 statement_cache;
          timeout = Some timeout;
          link = None;
          status = P.Idle;
          pid = 0;
          key = "";
          protocol_minor = 0;
          settings = [];
          reached = None;
          heard;
        }
      in
      match establish t with
      | link ->
          t.link <- Some link;
          Ok t
      | exception Fail f -> Error (connect_error_of_failure f))

let connect ~sw ~net ~mono_clock ?resolver ?(parameters = [])
    ?(timeout = Mtime.Span.(30 * s)) ?(statement_cache = 256) conninfo =
  open_connection ~sw ~net ~clock:mono_clock ~resolver ~parameters ~timeout
    ~statement_cache ~heard:None conninfo

(* Cancelling *)

(* 54.2.8: a separate connection to the same server. Waits for the server
   to close it, so the request was read when this returns, or until
   [within] passes. Safe to call from another fiber. A failure before the
   request was written did nothing. *)
let send_cancel t ~within =
  match t.reached with
  | None -> Ok ()
  | Some { endpoint; address; secure } -> (
      let sent = ref false in
      match
        Eio.Switch.run (fun sw ->
            bounded ~clock:t.clock within (fun () ->
                let socket =
                  (guard (fun () -> Eio.Net.connect ~sw t.net address)
                    :> socket)
                in
                let flow =
                  match (secure, t.tls) with
                  | false, _ | true, None -> socket
                  | true, Some config -> (
                      match t.conninfo.ssl_negotiation with
                      | C.Direct ->
                          fst (handshake config endpoint socket ~direct:true)
                      | C.Postgres -> (
                          match negotiate config endpoint socket with
                          | Encrypted (flow, _) -> flow
                          | Declined | Errored ->
                              fail (Refused "the server no longer offers TLS")))
                in
                let request =
                  encode (P.Cancel_request { pid = t.pid; key = t.key })
                in
                sent := true;
                guard (fun () -> Eio.Flow.copy_string request flow);
                let buf = Cstruct.create 64 in
                let rec until_closed () =
                  match Eio.Flow.single_read flow buf with
                  | _ -> until_closed ()
                  | exception End_of_file -> ()
                in
                guard until_closed))
      with
      | () -> Ok ()
      | exception Fail f ->
          Error
            (if !sent then error_of_failure f else connect_error_of_failure f))

let cancel t = send_cancel t ~within:t.timeout

(* The answer queue *)

(* What was sent is lost for [e]; what was only queued was never sent.
   The connection takes nothing more, and the link is handed back with its
   socket still open. *)
let detach t e =
  match t.link with
  | None -> None
  | Some link ->
      t.link <- None;
      Buffer.reset link.out;
      let lose q e =
        Queue.iter (fun r -> r.lost e) q;
        Queue.clear q
      in
      lose link.sent e;
      lose link.unsent Closed;
      Some link

let break t e = Option.iter (fun link -> close_quietly link.socket) (detach t e)

(* A cancel request is a connect, perhaps a TLS handshake, and one small
   message on a server that answers within milliseconds; 5 s is far past
   that, and short enough that a caller already given up on waits little
   more. *)
let cancel_request = Mtime.Span.(5 * s)

(* A cancel the driver sends for a caller already given up on, which may
   be shielded, has a bound of its own: the connection's timeout may be
   lifted, and that caller is not made to wait as long again. *)
let cancel_given_up t =
  let within =
    match t.timeout with
    | Some span when Mtime.Span.is_shorter span ~than:cancel_request -> span
    | Some _ | None -> cancel_request
  in
  send_cancel t ~within:(Some within)

(* 54.2.8: a timeout, a cancellation or a raise from the caller's callback
   leaves the statement running at the server, which would run it to its
   end for nobody, so it is cancelled there, shielded, since a cancelled
   caller is one it is sent for. The connection takes nothing more before
   the cancel goes, so the cancel can stop no statement sent after; its
   socket closes only after, since a pooling proxy drops a cancel for a
   client already gone. *)
let stop t e =
  let link = detach t e in
  Fun.protect
    ~finally:(fun () ->
      Option.iter (fun link -> close_quietly link.socket) link)
    (fun () ->
      Eio.Cancel.protect (fun () ->
          ignore (cancel_given_up t : (unit, error) result)))

(* Closing, or an exception from the caller's callback, leaves what was
   sent with no answer anybody reads. *)
let unread = Broken (`Closed, "the connection was closed with the answer unread")

let run t f =
  let answer =
    match t.link with
    | None -> Error Closed
    | Some link -> (
        match exchange t link (fun () -> f link) with
        | answer -> answer
        | exception Fail (Refused _ as e) -> Error e
        | exception Fail Timeout ->
            stop t Timeout;
            Error Timeout
        | exception Fail e ->
            break t e;
            Error e
        | exception ex ->
            let bt = Printexc.get_raw_backtrace () in
            stop t unread;
            Printexc.raise_with_backtrace ex bt)
  in
  Result.map_error error_of_failure answer

let enqueue link bytes reply =
  Buffer.add_string link.out bytes;
  Queue.add reply link.unsent

let take_queued link =
  let bytes = Buffer.contents link.out in
  if Buffer.length link.out > piece then Buffer.reset link.out
  else Buffer.clear link.out;
  Queue.transfer link.unsent link.sent;
  bytes

(* Replies are read strictly in send order, through [target]'s or all. *)
let rec read_through link target =
  match Queue.take_opt link.sent with
  | None -> ()
  | Some r -> (
      r.read ();
      match target with
      | Some target when r == target -> ()
      | Some _ | None -> read_through link target)

(* Write and read concurrently: writing everything first can deadlock with
   both sides' buffers full. While writing, every reply is read, not just
   up to [through]'s, since the server stops reading while its answers
   wait. Only one reply of one piece is written first, saving a fiber per
   round trip: the socket buffers hold that much, where a batch's answers
   can outgrow them while it is still being written. *)
let drive ?through t link =
  let last = Queue.fold (fun _ r -> Some r) None link.unsent in
  let bytes = take_queued link in
  if String.length bytes = 0 then read_through link through
  else if Queue.length link.sent <= 1 && String.length bytes <= piece then begin
    write t link bytes;
    read_through link through
  end
  else
    Eio.Fiber.both
      (fun () -> write t link bytes)
      (fun () ->
        read_through link (match through with None -> None | Some _ -> last))

(* 54.2.7: consumes asynchronous messages, or a fatal error, already
   received between exchanges, without blocking. *)
let rec unsolicited t link =
  match P.next link.reader with
  | Error m -> fail (Protocol m)
  | Ok None -> ()
  | Ok (Some m) when asynchronous t m -> unsolicited t link
  | Ok (Some (P.Error_response f)) -> fail (Server (Server_error.of_fields f))
  | Ok (Some m) ->
      out_of_turn "54.2.7 Asynchronous Operations" m "between exchanges"

(* Statements *)

let copy_refused =
  Refused
    "the statement is a COPY, which query and script do not carry: copy_in and \
     copy_out do"

(* Fixed text: the real reason may quote the data. *)
let copy_failed = "the client ended the COPY"

(* An unexpected COPY FROM STDIN is ended with CopyFail (plus a Sync under
   the extended protocol, whose Sync was ignored in copy-in mode). If more
   was already pipelined behind it, the server would read that as COPY
   data, so the connection is closed instead. *)
let refuse_copy_in t link ~extended =
  if Queue.is_empty link.sent && not link.writing then
    write t link
      (encode (P.Copy_fail copy_failed) ^ if extended then encode P.Sync else "")
  else begin
    break t copy_refused;
    fail copy_refused
  end

let column_of (f : P.field) =
  { Column.name = f.name; type_oid = f.type_oid; format = f.format }

let columns_of fields = Array.of_list (List.map column_of fields)

(* Sent with the next write. Closing a missing name is not an error. *)
let close_statements t link names =
  match names with
  | [] -> ()
  | names ->
      let bytes =
        String.concat ""
          (List.map
             (fun name -> encode (P.Close { target = P.Statement; name }))
             names
          @ [ encode P.Sync ])
      in
      let rec read () =
        match message t link with
        | P.Close_complete | P.Error_response _ -> read ()
        | P.Ready_for_query s -> t.status <- s
        | m -> out_of_turn "54.2.3 Extended Query" m "in answer to a Close"
      in
      enqueue link bytes { read; lost = ignore }

let used (c : cache) =
  c.uses <- c.uses + 1;
  c.uses

let cached link sql =
  match Hashtbl.find_opt link.cache.statements sql with
  | None -> None
  | Some (s, last) ->
      last := used link.cache;
      Some s

let drop link sql s =
  match Hashtbl.find_opt link.cache.statements sql with
  | Some (held, _) when held == s -> Hashtbl.remove link.cache.statements sql
  | Some _ | None -> ()

let forget t link sql s =
  drop link sql s;
  close_statements t link [ s.name ]

let remember t link sql s =
  let c = link.cache in
  if Hashtbl.length c.statements >= c.capacity then begin
    let oldest =
      Hashtbl.fold
        (fun sql (s, last) oldest ->
          match oldest with
          | Some (_, _, before) when before <= !last -> oldest
          | Some _ | None -> Some (sql, s, !last))
        c.statements None
    in
    Option.iter (fun (sql, s, _) -> forget t link sql s) oldest
  end;
  Hashtbl.replace c.statements sql (s, ref (used c))

(* [DISCARD ALL] and [DEALLOCATE] by the caller invalidate the cache; the
   tag does not name which statement, so all are dropped. *)
let dropped_by t link tag =
  match Tag.command tag with
  | "DISCARD ALL" | "DEALLOCATE ALL" -> Hashtbl.reset link.cache.statements
  | "DEALLOCATE" ->
      let names =
        Hashtbl.fold
          (fun _ (s, _) names -> s.name :: names)
          link.cache.statements []
      in
      Hashtbl.reset link.cache.statements;
      close_statements t link names
  | _ -> ()

(* 0A000 "cached plan must not change result type", identified by the
   routine field since the message is localised. *)
let stale = function
  | Server e ->
      String.equal (Server_error.sqlstate e) "0A000"
      && Option.equal String.equal (Server_error.field e 'R')
           (Some "RevalidateCachedQuery")
  | Refused _ | Timeout | Broken _ | Protocol _ | Closed -> false

type use =
  | Unnamed  (** the cache is off: the unnamed statement, parsed each time *)
  | First of string * statement
      (** its first use on this link, which parses and describes it *)
  | Again of string * statement  (** parsed already, or being parsed *)

(* A new statement enters the cache only after encoding succeeds. *)
let prepare link sql =
  if link.cache.capacity = 0 then
    (Unnamed, [ P.Parse { name = ""; query = sql } ])
  else
    match cached link sql with
    | Some s -> (Again (sql, s), [])
    | None ->
        let c = link.cache in
        c.named <- c.named + 1;
        (* Not s1, which a caller's own PREPARE may use. *)
        let s =
          {
            name = Printf.sprintf "postgres_eio_%d" c.named;
            prepared = Parsing;
          }
        in
        ( First (sql, s),
          [
            P.Parse { name = s.name; query = sql };
            P.Describe { target = P.Statement; name = s.name };
          ] )

let name_of_use = function
  | Unnamed -> ""
  | First (_, s) | Again (_, s) -> s.name

let queue_use t link use messages reply =
  let bytes = String.concat "" (List.map encode messages) in
  (match use with
  | First (sql, s) -> remember t link sql s
  | Unnamed | Again _ -> ());
  enqueue link bytes reply

let first failed e = match failed with Some _ -> failed | None -> Some e

(* Keeps the cache in sync with the server: a refused Parse has nothing to
   close, a stale plan is closed for reparsing, and pipelined uses after a
   refused Parse report that refusal, not "statement does not exist". *)
let concluded t link use ~parsed failed =
  match (use, failed) with
  | Unnamed, _ | (First _ | Again _), None -> failed
  | First (sql, s), Some e when not parsed ->
      s.prepared <- Unparsed e;
      drop link sql s;
      failed
  | (First (sql, s) | Again (sql, s)), Some e when stale e ->
      forget t link sql s;
      failed
  | Again (_, { prepared = Unparsed e; _ }), Some _ -> Some e
  | (First _ | Again _), Some _ -> failed

(* Describe reports text; apply the formats the Bind asked for. *)
let as_bound described (results : P.format array) =
  if Array.length results = 0 then described
  else
    Array.mapi
      (fun i (c : Column.t) ->
        if i < Array.length results then { c with format = results.(i) } else c)
      described

(* 54.2.3: always read to ReadyForQuery; after an error the server skips
   to the Sync. *)
let read_statement t link use ~results ~columns ~init ~row =
  let describe m described =
    match use with
    | First (_, s) -> s.prepared <- Described described
    | Unnamed -> columns described
    | Again _ ->
        out_of_turn "54.2.3 Extended Query" m
          "for a statement described already"
  in
  let rec loop acc tag failed parsed =
    match message t link with
    | P.Parse_complete -> loop acc tag failed true
    | P.Parameter_description _ -> loop acc tag failed parsed
    | P.Row_description fields as m ->
        describe m (columns_of fields);
        loop acc tag failed parsed
    | P.No_data as m ->
        describe m [||];
        loop acc tag failed parsed
    | P.Bind_complete as m ->
        (match use with
        | First (_, s) | Again (_, s) -> (
            match s.prepared with
            | Described described -> columns (as_bound described results)
            | Parsing | Unparsed _ ->
                out_of_turn "54.2.3 Extended Query" m
                  "for a statement never described")
        | Unnamed -> ());
        loop acc tag failed parsed
    | P.Data_row cells -> (
        match failed with
        | Some _ -> loop acc tag failed parsed
        | None -> loop (row acc cells) tag failed parsed)
    | P.Command_complete s ->
        let tag = Tag.of_string s in
        dropped_by t link tag;
        loop acc tag failed parsed
    | P.Empty_query_response -> loop acc Tag.empty failed parsed
    | P.Error_response f ->
        loop acc tag (first failed (Server (Server_error.of_fields f))) parsed
    | P.Copy_in_response _ ->
        refuse_copy_in t link ~extended:true;
        loop acc tag (first failed copy_refused) parsed
    | P.Copy_out_response _ | P.Copy_data _ | P.Copy_done ->
        loop acc tag (first failed copy_refused) parsed
    | P.Ready_for_query s -> (
        t.status <- s;
        match concluded t link use ~parsed failed with
        | Some e -> Error e
        | None -> Ok (acc, tag))
    | m -> out_of_turn "54.2.3 Extended Query" m "in answer to a statement"
  in
  loop init Tag.empty None false

let bind ?(results = [||]) name params =
  P.Bind
    { portal = ""; statement = name; params; results = Array.to_list results }

let execute_all = P.Execute { portal = ""; max_rows = 0 }

let queue_statement t link sql ~params ~results ~columns ~init ~row ~answered =
  let use, begun = prepare link sql in
  let described =
    match use with
    | Unnamed -> [ P.Describe { target = P.Portal; name = "" } ]
    | First _ | Again _ -> []
  in
  let reply =
    {
      read =
        (fun () ->
          answered (read_statement t link use ~results ~columns ~init ~row));
      lost = (fun e -> answered (Error e));
    }
  in
  queue_use t link use
    (begun
    @ (bind ~results (name_of_use use) params :: described)
    @ [ execute_all; P.Sync ])
    reply;
  reply

let binary_needs_the_cache =
  Refused
    "binary results need the statement cache, which is off on this connection: \
     a statement's columns have to be known before it is bound"

(* Binary results need column types before Bind, so a new statement costs
   one extra round trip to describe it; cached runs cost none. *)
let described_for_binary t link sql =
  drive t link;
  let held () =
    match cached link sql with
    | Some { prepared = Described columns; _ } -> Some columns
    | Some { prepared = Parsing | Unparsed _; _ } | None -> None
  in
  match held () with
  | Some columns -> Ok columns
  | None -> (
      let use, begun = prepare link sql in
      let answer = ref (Error Closed) in
      let reply =
        {
          read =
            (fun () ->
              answer :=
                Result.map ignore
                  (read_statement t link use ~results:[||] ~columns:ignore
                     ~init:() ~row:(fun () _ -> ())));
          lost = (fun e -> answer := Error e);
        }
      in
      queue_use t link use (begun @ [ P.Sync ]) reply;
      drive ~through:reply t link;
      match (!answer, held ()) with
      | Error e, _ -> Error e
      | Ok (), Some columns -> Ok columns
      | Ok (), None ->
          fail
            (Protocol
               "54.2.3 Extended Query: a statement described with no \
                RowDescription or NoData"))

let formats_for (columns : Column.t array) =
  Array.map
    (fun (c : Column.t) -> if Value.binary c.type_oid then P.Binary else P.Text)
    columns

(* Retry a stale plan once, only outside a transaction: inside, the
   transaction is already aborted. *)
let once_more_if_stale t answer again =
  match (answer, t.status) with
  | Error e, P.Idle when stale e -> again ()
  | answer, (P.Idle | P.In_transaction | P.Failed) -> answer

let query ?(columns = ignore) ?(binary = false) t sql ~params ~init ~row =
  run t (fun link ->
      let attempt () =
        let results =
          if not binary then Ok [||]
          else if link.cache.capacity = 0 then Error binary_needs_the_cache
          else Result.map formats_for (described_for_binary t link sql)
        in
        match results with
        | Error e -> Error e
        | Ok results ->
            let answer = ref (Error Closed) in
            let reply =
              queue_statement t link sql ~params ~results ~columns ~init ~row
                ~answered:(fun a -> answer := a)
            in
            drive ~through:reply t link;
            !answer
      in
      once_more_if_stale t (attempt ()) attempt)

let execute t sql ~params =
  Result.map snd (query t sql ~params ~init:() ~row:(fun () _ -> ()))

(* One Sync for all rows: a single implicit transaction. *)
let read_many t link use =
  let describe m described =
    match use with
    | First (_, s) -> s.prepared <- Described described
    | Unnamed | Again _ ->
        out_of_turn "54.2.3 Extended Query" m "for a statement not described"
  in
  let rec loop tags failed parsed =
    match message t link with
    | P.Parse_complete -> loop tags failed true
    | P.Parameter_description _ | P.Bind_complete | P.Data_row _ ->
        loop tags failed parsed
    | P.Row_description fields as m ->
        describe m (columns_of fields);
        loop tags failed parsed
    | P.No_data as m ->
        describe m [||];
        loop tags failed parsed
    | P.Command_complete s ->
        let tag = Tag.of_string s in
        dropped_by t link tag;
        loop (tag :: tags) failed parsed
    | P.Empty_query_response -> loop (Tag.empty :: tags) failed parsed
    | P.Error_response f ->
        loop tags (first failed (Server (Server_error.of_fields f))) parsed
    | P.Copy_in_response _ ->
        refuse_copy_in t link ~extended:true;
        loop tags (first failed copy_refused) parsed
    | P.Copy_out_response _ | P.Copy_data _ | P.Copy_done ->
        loop tags (first failed copy_refused) parsed
    | P.Ready_for_query s -> (
        t.status <- s;
        match concluded t link use ~parsed failed with
        | Some e -> Error e
        | None -> Ok (List.rev tags))
    | m -> out_of_turn "54.2.3 Extended Query" m "in answer to a batch"
  in
  loop [] None false

let execute_many t sql ~params =
  run t (fun link ->
      match params with
      | [] -> Ok []
      | rows ->
          let attempt () =
            let use, begun = prepare link sql in
            let name = name_of_use use in
            let answer = ref (Error Closed) in
            let reply =
              {
                read = (fun () -> answer := read_many t link use);
                lost = (fun e -> answer := Error e);
              }
            in
            queue_use t link use
              (begun
              @ List.concat_map
                  (fun params -> [ bind name params; execute_all ])
                  rows
              @ [ P.Sync ])
              reply;
            drive ~through:reply t link;
            !answer
          in
          once_more_if_stale t (attempt ()) attempt)

let read_script t link =
  let rec loop failed =
    match message t link with
    | P.Row_description _ | P.Data_row _ | P.Empty_query_response
    | P.Copy_data _ | P.Copy_done ->
        loop failed
    | P.Command_complete s ->
        dropped_by t link (Tag.of_string s);
        loop failed
    | P.Error_response f ->
        loop (first failed (Server (Server_error.of_fields f)))
    | P.Copy_in_response _ ->
        refuse_copy_in t link ~extended:false;
        loop (first failed copy_refused)
    | P.Copy_out_response _ -> loop (first failed copy_refused)
    | P.Ready_for_query s -> (
        t.status <- s;
        match failed with Some e -> Error e | None -> Ok ())
    | m -> out_of_turn "54.2.2 Simple Query" m "in answer to a query"
  in
  loop None

let script t sql =
  run t (fun link ->
      let bytes = encode (P.Query sql) in
      let answer = ref (Error Closed) in
      let reply =
        {
          read = (fun () -> answer := read_script t link);
          lost = (fun e -> answer := Error e);
        }
      in
      enqueue link bytes reply;
      drive ~through:reply t link;
      !answer)

type description = { parameters : Oid.t list; columns : Column.t array }

(* Uses the unnamed statement, so the cache is untouched. *)
let read_description t link =
  let rec loop parameters columns failed =
    match message t link with
    | P.Parse_complete -> loop parameters columns failed
    | P.Parameter_description oids -> loop oids columns failed
    | P.Row_description fields -> loop parameters (columns_of fields) failed
    | P.No_data -> loop parameters [||] failed
    | P.Error_response f ->
        loop parameters columns
          (first failed (Server (Server_error.of_fields f)))
    | P.Ready_for_query s -> (
        t.status <- s;
        match failed with
        | Some e -> Error e
        | None -> Ok { parameters; columns })
    | m -> out_of_turn "54.2.3 Extended Query" m "in answer to a Describe"
  in
  loop [] [||] None

let describe t sql =
  run t (fun link ->
      let bytes =
        String.concat ""
          [
            encode (P.Parse { name = ""; query = sql });
            encode (P.Describe { target = P.Statement; name = "" });
            encode P.Sync;
          ]
      in
      let answer = ref (Error Closed) in
      let reply =
        {
          read = (fun () -> answer := read_description t link);
          lost = (fun e -> answer := Error e);
        }
      in
      enqueue link bytes reply;
      drive ~through:reply t link;
      !answer)

module Pipeline = struct
  type conn = t

  type 'a answer = {
    conn : conn;
    mutable reply : reply option;
    mutable result : ('a, failure) result option;
  }

  let queued conn sql ~params ~columns ~init ~row ~finish =
    let a = { conn; reply = None; result = None } in
    let answered r = a.result <- Some (finish r) in
    (match conn.link with
    | None -> answered (Error Closed)
    | Some link -> (
        match
          queue_statement conn link sql ~params ~results:[||] ~columns ~init
            ~row ~answered
        with
        | reply -> a.reply <- Some reply
        | exception Fail e -> answered (Error e)));
    a

  let query ?(columns = ignore) conn sql ~params ~init ~row =
    queued conn sql ~params ~columns ~init ~row ~finish:Fun.id

  let execute conn sql ~params =
    queued conn sql ~params ~columns:ignore ~init:()
      ~row:(fun () _ -> ())
      ~finish:(Result.map snd)

  let get a =
    (match (a.result, a.reply) with
    | None, Some reply ->
        ignore
          (run a.conn (fun link ->
               drive ~through:reply a.conn link;
               Ok ())
            : (unit, error) result)
    | (Some _ | None), _ -> ());
    Result.map_error error_of_failure
      (match a.result with Some r -> r | None -> Error Closed)

  (* Also catches a session the server ended while nobody was reading. *)
  let drain conn =
    run conn (fun link ->
        drive conn link;
        unsolicited conn link;
        Ok ())

  let flush conn =
    run conn (fun link ->
        let bytes = take_queued link in
        if String.length bytes > 0 then write conn link bytes;
        Ok ())
end

(* COPY *)

(* 54.2.6: COPY uses the extended protocol so it is exactly one statement.
   Copy-in mode ignores the Sync, so another follows the data. A COPY is
   not pipelined: earlier answers are read first. *)
let copy_statement sql =
  String.concat ""
    [
      encode (P.Parse { name = ""; query = sql });
      encode (bind "" []);
      encode execute_all;
      encode P.Sync;
    ]

(* Only the answer reveals the statement's kind, so it has already run. *)
let not_a_copy direction =
  Refused
    (Printf.sprintf
       "the statement is not a COPY %s, and it has run: only the server's \
        answer says what a statement was"
       direction)

let rec answer t link =
  match message t link with
  | P.Parse_complete | P.Bind_complete -> answer t link
  | m -> m

(* 54.2.6: after an error the server skips to the Sync, so the rest is
   read to ReadyForQuery whatever came first. *)
let rec copy_rest ?(awaited = true) ?(refused = ignore) t link ~tag ~failed m =
  let continue ~tag ~failed =
    copy_rest ~awaited ~refused t link ~tag ~failed (message ~awaited t link)
  in
  match m with
  | P.Command_complete s -> continue ~tag:(Tag.of_string s) ~failed
  | P.Parse_complete | P.Bind_complete | P.No_data | P.Row_description _
  | P.Data_row _ | P.Empty_query_response | P.Copy_out_response _
  | P.Copy_data _ | P.Copy_done ->
      continue ~tag ~failed
  | P.Copy_in_response _ ->
      refuse_copy_in t link ~extended:true;
      continue ~tag ~failed
  | P.Error_response f ->
      refused ();
      continue ~tag ~failed:(first failed (Server (Server_error.of_fields f)))
  | P.Ready_for_query s -> (
      t.status <- s;
      match failed with Some e -> Error e | None -> Ok tag)
  | m -> out_of_turn "54.2.6 COPY Operations" m "in answer to a COPY"

type 'a outcome = Answered of 'a | Raised of exn * Printexc.raw_backtrace

(* Data is written while answers are read: the server may reply per row
   (e.g. trigger notices), and writing alone could deadlock. If [send]
   raises, the COPY is ended cleanly with CopyFail and the exception is
   re-raised after, so the connection survives.

   The timeout counts only from the last byte written, since the server
   is silent while data flows. *)
let copy_in_with t sql send =
  let copied =
    run t (fun link ->
        drive t link;
        write t link (copy_statement sql);
        match answer t link with
        | P.Copy_in_response _ -> (
            let server_refused = ref false in
            let finish bytes =
              write t link bytes;
              if link.waiting = 0 then link.moved <- now t;
              link.waiting <- link.waiting + 1
            in
            let fail_copy () =
              finish (encode (P.Copy_fail copy_failed) ^ encode P.Sync)
            in
            let writer () =
              match send link ~stop:(fun () -> !server_refused) with
              | () ->
                  finish
                    (if !server_refused then encode P.Sync
                     else encode P.Copy_done ^ encode P.Sync);
                  `Sent
              | exception Fail (Refused _ as e) ->
                  fail_copy ();
                  `Refused e
              | exception (Fail _ as ex) -> raise ex
              | exception (Eio.Cancel.Cancelled _ as ex) -> raise ex
              | exception ex ->
                  let bt = Printexc.get_raw_backtrace () in
                  fail_copy ();
                  `Raised (ex, bt)
            in
            let reader () =
              copy_rest ~awaited:false
                ~refused:(fun () -> server_refused := true)
                t link ~tag:Tag.empty ~failed:None
                (message ~awaited:false t link)
            in
            let sent, answered = Eio.Fiber.pair writer reader in
            link.waiting <- link.waiting - 1;
            match sent with
            | `Sent -> Result.map (fun tag -> Answered tag) answered
            | `Refused e -> Error e
            | `Raised (ex, bt) -> Ok (Raised (ex, bt)))
        | P.Error_response _ as m ->
            Result.map
              (fun tag -> Answered tag)
              (copy_rest t link ~tag:Tag.empty ~failed:None m)
        | m ->
            Result.map
              (fun tag -> Answered tag)
              (copy_rest t link ~tag:Tag.empty
                 ~failed:(Some (not_a_copy "FROM STDIN"))
                 m))
  in
  match copied with
  | Ok (Answered tag) -> Ok tag
  | Ok (Raised (ex, bt)) -> Printexc.raise_with_backtrace ex bt
  | Error e -> Error e

(* Bytes per CopyData: enough that one write carries many rows. *)
let copy_chunk = 65536

let copy_in t sql source =
  copy_in_with t sql (fun link ~stop ->
      let buf = Cstruct.create copy_chunk in
      let rec go () =
        if not (stop ()) then
          match Eio.Flow.single_read source buf with
          | n ->
              write t link (encode (P.Copy_data (Cstruct.to_string ~len:n buf)));
              go ()
          | exception End_of_file -> ()
      in
      go ())

let identifier what name =
  if String.contains name '\000' then
    Error
      (`Refused
         (Printf.sprintf "%s holds a NUL byte, which no identifier can" what))
  else Ok ("\"" ^ String.concat "\"\"" (String.split_on_char '"' name) ^ "\"")

(* COPY text: tab-separated, newline-terminated, [\N] for NULL; backslash,
   tab, newline and CR are escaped. *)
let add_row b cells =
  Array.iteri
    (fun i cell ->
      if i > 0 then Buffer.add_char b '\t';
      match cell with
      | None -> Buffer.add_string b "\\N"
      | Some v ->
          String.iter
            (function
              | '\\' -> Buffer.add_string b "\\\\"
              | '\t' -> Buffer.add_string b "\\t"
              | '\n' -> Buffer.add_string b "\\n"
              | '\r' -> Buffer.add_string b "\\r"
              | '\000' ->
                  fail
                    (Refused
                       "a value holds a NUL byte, which COPY's text format \
                        cannot carry")
              | c -> Buffer.add_char b c)
            v)
    cells;
  Buffer.add_char b '\n'

let copy_in_rows t ?schema ~table ~columns rows =
  let ( let* ) = Result.bind in
  let* target =
    let* table = identifier "the table's name" table in
    match schema with
    | None -> Ok table
    | Some s ->
        let* s = identifier "the schema's name" s in
        Ok (s ^ "." ^ table)
  in
  let* columns =
    List.fold_right
      (fun c acc ->
        let* acc = acc in
        let* c = identifier "a column's name" c in
        Ok (c :: acc))
      columns (Ok [])
  in
  let sql =
    Printf.sprintf "copy %s%s from stdin" target
      (match columns with [] -> "" | cs -> " (" ^ String.concat ", " cs ^ ")")
  in
  copy_in_with t sql (fun link ~stop ->
      let b = Buffer.create copy_chunk in
      let flush () =
        if Buffer.length b > 0 then begin
          write t link (encode (P.Copy_data (Buffer.contents b)));
          Buffer.reset b
        end
      in
      let rec go rows =
        if not (stop ()) then
          match rows () with
          | Seq.Nil -> flush ()
          | Seq.Cons (cells, rest) ->
              add_row b cells;
              if Buffer.length b >= copy_chunk then flush ();
              go rest
      in
      go rows)

let copy_out_with t sql ~init ~chunk =
  run t (fun link ->
      drive t link;
      write t link (copy_statement sql);
      match answer t link with
      | P.Copy_out_response copy ->
          let rec data acc =
            match message t link with
            | P.Copy_data d -> data (chunk copy acc d)
            | P.Copy_done ->
                Result.map
                  (fun tag -> (acc, tag))
                  (copy_rest t link ~tag:Tag.empty ~failed:None (message t link))
            | P.Error_response _ as m ->
                Result.map
                  (fun tag -> (acc, tag))
                  (copy_rest t link ~tag:Tag.empty ~failed:None m)
            | m -> out_of_turn "54.2.6 COPY Operations" m "inside a COPY OUT"
          in
          data init
      | P.Error_response _ as m ->
          Result.map
            (fun tag -> (init, tag))
            (copy_rest t link ~tag:Tag.empty ~failed:None m)
      | m ->
          Result.map
            (fun tag -> (init, tag))
            (copy_rest t link ~tag:Tag.empty
               ~failed:(Some (not_a_copy "TO STDOUT"))
               m))

let copy_out t sql ~init ~chunk =
  copy_out_with t sql ~init ~chunk:(fun _ acc d -> chunk acc d)

(* Backslash + [b f n r t v], 1-3 octal digits, or [x] + 1-2 hex digits;
   before anything else, the character itself. *)
let unescape field =
  if String.equal field "\\N" then None
  else if not (String.contains field '\\') then Some field
  else
    let n = String.length field in
    let b = Buffer.create n in
    let value c =
      match c with
      | '0' .. '9' -> Some (Char.code c - Char.code '0')
      | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
      | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
      | _ -> None
    in

    let digits i ~max ~base =
      let rec go j v =
        match if j < n && j - i < max then value field.[j] else None with
        | Some d when d < base -> go (j + 1) ((v * base) + d)
        | Some _ | None -> (j, v)
      in
      go i 0
    in
    let hex c = Option.is_some (value c) in
    let rec go i =
      if i >= n then ()
      else if (not (Char.equal field.[i] '\\')) || i + 1 = n then (
        Buffer.add_char b field.[i];
        go (i + 1))
      else
        let escaped c =
          Buffer.add_char b c;
          go (i + 2)
        in
        match field.[i + 1] with
        | 'b' -> escaped '\b'
        | 'f' -> escaped '\012'
        | 'n' -> escaped '\n'
        | 'r' -> escaped '\r'
        | 't' -> escaped '\t'
        | 'v' -> escaped '\011'
        | '0' .. '7' ->
            let j, v = digits (i + 1) ~max:3 ~base:8 in
            Buffer.add_char b (Char.chr (v land 0xff));
            go j
        | 'x' when i + 2 < n && hex field.[i + 2] ->
            let j, v = digits (i + 2) ~max:2 ~base:16 in
            Buffer.add_char b (Char.chr v);
            go j
        | c -> escaped c
    in
    go 0;
    Some (Buffer.contents b)

(* Rows may span CopyData messages: the server's don't, but the spec does
   not promise it. *)
let copy_out_rows t ~select ~init ~row =
  let held = Buffer.create 256 in
  let chunk (copy : P.copy) acc data =
    let width = List.length copy.columns in
    let rec lines acc from =
      match String.index_from_opt data from '\n' with
      | None ->
          Buffer.add_substring held data from (String.length data - from);
          acc
      | Some j ->
          Buffer.add_substring held data from (j - from);
          let line = Buffer.contents held in
          Buffer.clear held;
          let cells =
            if width = 0 then [||]
            else
              Array.of_list (List.map unescape (String.split_on_char '\t' line))
          in
          lines (row acc cells) (j + 1)
    in
    lines acc 0
  in
  match
    copy_out_with t (Printf.sprintf "copy (%s) to stdout" select) ~init ~chunk
  with
  | Ok _ when Buffer.length held > 0 ->
      let e = Protocol "54.2.6 COPY Operations: the data ended inside a row" in
      break t e;
      Error (error_of_failure e)
  | answer -> answer

(* Lifecycle *)

type transaction_status = Idle | In_transaction | Failed

let status t =
  match t.status with
  | P.Idle -> Idle
  | P.In_transaction -> In_transaction
  | P.Failed -> Failed

let parameter t name = List.assoc_opt name t.settings
let closed t = Option.is_none t.link
let statement_cache t = t.statement_cache
let timeout t = t.timeout
let set_timeout t ~timeout = t.timeout <- timeout

(* The Terminate is bounded: a server that stopped reading never takes it. *)
let close t =
  match t.link with
  | None -> ()
  | Some link ->
      (try
         bounded ~clock:t.clock t.timeout (fun () ->
             guard (fun () ->
                 Eio.Flow.copy_string (encode P.Terminate) link.flow))
       with Fail _ -> ());
      break t unread

(* Same target, credentials and parameters; the statement cache starts
   empty. *)
let revive t =
  close t;
  match establish t with
  | link ->
      t.link <- Some link;
      Ok ()
  | exception Fail f -> Error (connect_error_of_failure f)

(* LISTEN/NOTIFY *)

(* Postgres's limit, checked before sending. *)
let payload_limit = 8000

let notify t ~channel payload =
  if String.length payload >= payload_limit then
    Error
      (`Refused
         (Printf.sprintf
            "a notification's payload of %d bytes, where Postgres takes fewer \
             than %d"
            (String.length payload) payload_limit))
  else
    Result.map ignore
      (execute t "select pg_notify($1, $2)"
         ~params:[ Some channel; Some payload ])

(* Waits on socket readiness, bounded by [within], never on a cancellable
   read: tls-eio stores a cancelled read's exception as the session error
   and raises it on the next write, so a TLS listener would fail at its
   first silence. Once bytes arrive, the read runs under the normal
   timeout. Without a descriptor, a plain socket is read under the bound;
   a TLS one waits unbounded. Bytes already read are parsed first: a
   notification read with the last reply is in them, and the socket may
   stay silent until the next keep-alive.

   Readiness is awaited outside the exchange, since it reads nothing: a
   cancellation there keeps the connection, and the usual loop races this
   wait against a tick. The read after readiness is shielded, so it is
   never cut off midway. *)
let heard_within t ~within:bound =
  let within f =
    match Eio.Time.Timeout.run (Eio.Time.Timeout.v t.clock bound) f with
    | Ok n -> Some n
    | Error `Timeout -> None
  in
  let took link n =
    P.feed link.reader (Cstruct.sub link.buf 0 n);
    unsolicited t link;
    Ok true
  in
  let read link =
    waited t link (fun () -> Eio.Flow.single_read link.flow link.buf)
  in
  let buffered () =
    match t.heard with Some q -> not (Queue.is_empty q) | None -> false
  in
  match
    run t (fun link ->
        drive t link;
        unsolicited t link;
        Ok link)
  with
  | Error e -> Error e
  | Ok _ when buffered () -> Ok true
  | Ok link -> (
      match Eio_unix.Resource.fd_opt link.socket with
      | Some fd -> (
          match
            within (fun () ->
                Eio_unix.Fd.use_exn "heard_within" fd Eio_unix.await_readable;
                Ok ())
          with
          | None -> Ok false
          | Some () ->
              Eio.Cancel.protect (fun () ->
                  run t (fun link -> took link (read link))))
      | None when not link.secure ->
          run t (fun link ->
              match
                within (fun () ->
                    Ok
                      (guard (fun () -> Eio.Flow.single_read link.flow link.buf)))
              with
              | None -> Ok false
              | Some n -> took link n)
      | None -> run t (fun link -> took link (read link)))

module Listener = struct
  type conn = t

  type nonrec notification = notification = {
    channel : string;
    payload : string;
    pid : int;
  }

  type event = Notification of notification | Reconnected

  type t = {
    conn : conn;
    heard : notification Queue.t;
    keep_alive : Mtime.Span.t;
    (* When the listener last heard the server, or last proved it alive: the
       keep-alive counts from it across calls, since a loop racing [next]
       against a shorter tick would otherwise never send one. *)
    mutable heard_at : Mtime.t;
    (* For re-listening after reconnect. *)
    mutable channels : string list;
    mutable stopped : bool;
  }

  let ( let* ) = Result.bind

  let connect ~sw ~net ~mono_clock ?resolver ?(parameters = [])
      ?(timeout = Mtime.Span.(30 * s)) ?(keep_alive = Mtime.Span.(10 * s))
      conninfo =
    let heard = Queue.create () in
    Result.map
      (fun conn ->
        {
          conn;
          heard;
          keep_alive;
          heard_at = now conn;
          channels = [];
          stopped = false;
        })
      (open_connection ~sw ~net ~clock:mono_clock ~resolver ~parameters ~timeout
         ~statement_cache:0 ~heard:(Some heard) conninfo)

  (* Quoted, so the name is case-sensitive. *)
  let command verb channel =
    let* name = identifier "a channel's name" channel in
    Ok (verb ^ " " ^ name)

  let listen t channel =
    let* sql = command "listen" channel in
    let* () = script t.conn sql in
    if not (List.exists (String.equal channel) t.channels) then
      t.channels <- t.channels @ [ channel ];
    Ok ()

  let unlisten t channel =
    let* sql = command "unlisten" channel in
    let* () = script t.conn sql in
    t.channels <- List.filter (fun c -> not (String.equal c channel)) t.channels;
    Ok ()

  (* Transport failures retry with backoff (the server may be restarting):
     at once, then doubling from a second, so a restart is caught quickly,
     up to half a minute, so a long outage is not hammered. So does an error
     of class 57P, which a restart answers with (57P01 shutting down, 57P03
     starting up). Any other server refusal is returned. *)
  let first_retry = Mtime.Span.s
  let last_retry = Mtime.Span.(30 * s)

  let transient : error -> bool = function
    | `Lost _ | `Unsent _ | `Connection `Closed -> true
    | `Server e -> String.starts_with ~prefix:"57P" (Server_error.sqlstate e)
    | `Refused _ -> false

  let reconnect t =
    let again () =
      let* () = revive t.conn in
      List.fold_left
        (fun acc channel ->
          let* () = acc in
          let* sql = command "listen" channel in
          script t.conn sql)
        (Ok ()) t.channels
    in
    let rec attempt wait =
      match again () with
      | Ok () ->
          t.heard_at <- now t.conn;
          Ok Reconnected
      | Error e when transient e ->
          Log.warn (fun m ->
              m "a listener could not reconnect, and tries again in %a: %s"
                Mtime.Span.pp wait (error_to_string e));
          Eio.Time.Mono.sleep_span t.conn.clock wait;
          let doubled = Mtime.Span.(2 * wait) in
          attempt
            (if Mtime.Span.is_longer doubled ~than:last_retry then last_retry
             else doubled)
      | Error e -> Error e
    in
    attempt first_retry

  let lost t e =
    Log.warn (fun m ->
        m "a listener lost its connection, and reconnects: %s"
          (error_to_string e));
    reconnect t

  (* Buffered notifications first; after a silent keep-alive span, an empty query
     proves the server is alive. The query is shielded, bounded by the
     timeout: a tick that cut it short would close the connection, and a
     loop racing [next] would reconnect at every keep-alive. *)
  let rec next t =
    if t.stopped then Error (`Connection `Closed)
    else
      match Queue.take_opt t.heard with
      | Some n -> Ok (Notification n)
      | None when closed t.conn -> reconnect t
      | None -> (
          let due =
            Option.value
              (Mtime.add_span t.heard_at t.keep_alive)
              ~default:Mtime.max_stamp
          in
          match heard_within t.conn ~within:(until ~now:(now t.conn) due) with
          | Ok true ->
              t.heard_at <- now t.conn;
              (* A caller cancelled during the shielded read leaves what
                 it read queued for its next call, rather than taking it
                 into an answer nobody receives. *)
              Eio.Fiber.check ();
              next t
          | Ok false -> (
              match Eio.Cancel.protect (fun () -> script t.conn "") with
              | Ok () ->
                  t.heard_at <- now t.conn;
                  Eio.Fiber.check ();
                  next t
              | Error e -> lost t e)
          | Error e -> lost t e)

  let close t =
    t.stopped <- true;
    close t.conn
end
