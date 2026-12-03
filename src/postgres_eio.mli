(** A Postgres driver for Eio.

    Its documents, a page for each part:
    [$(opam var postgres-eio:doc)/llms.txt].

    Protocol 3.0 and 3.2 over TCP, a Unix socket or TLS, with multi-host
    failover. Sign-in by SCRAM-SHA-256 (with channel binding when offered), MD5,
    client certificate, trust, or cleartext inside TLS only.

    Connections cache and pipeline statements, run batches in one round trip,
    COPY in and out, and read results as text or binary. {!Listener} receives
    notifications; {!Pool} lends connections in a clean state.

    The lower layers do no IO and can be used alone: {!Conninfo} (connection
    strings), {!Text}, {!Value}, {!Interval} and {!Oid} (cell values and their
    types). *)

module Conninfo = Conninfo
module Server_error = Server_error
module Tag = Tag
module Interval = Interval
module Text = Text
module Oid = Oid
module Column = Column
module Value = Value

include module type of struct
  include Connection
end

module Pool = Pool
