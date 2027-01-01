# sml-http

[![CI](https://github.com/sjqtentacles/sml-http/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-http/actions/workflows/ci.yml)

A pure, I/O-free HTTP/1.1 message model for Standard ML, following
[RFC 9110](https://www.rfc-editor.org/rfc/rfc9110) (semantics) and
[RFC 9112](https://www.rfc-editor.org/rfc/rfc9112) (message syntax). Everything
is a deterministic `input -> output` function over strings; there are no
sockets, threads, or OS calls in the core. That makes the whole thing
reproducible and testable without a network.

Builds and tests identically under **MLton** and **Poly/ML**.

## Features

- **Case-insensitive headers** (`Headers`): order-preserving multimap with
  `get`/`getAll`/`getCombined` (duplicates joined with `, ` per RFC 9110 §5.2),
  plus `add`/`set`/`remove`, list-valued fields (`getList`, `splitList`, RFC
  9110 §5.6.1) and `names`/`size`/`fold`/`map`/`filter`/`equal`.
- **Status table** (`Status`): reason phrases for the whole IANA registry,
  class predicates (`isSuccess`, `isRedirect`, `isClientError`,
  `isServerError`), `isKnown`, `isCacheableByDefault`, `allowsBody`.
- **Request/response records** with parsing and serialization. A message in
  canonical form (CRLF line ends, `Name: value`) round-trips byte-for-byte;
  see [Leniencies](#leniencies) for what is accepted beyond that.
- **Framing as pure decoders** (`Http`): `Content-Length` and
  `Transfer-Encoding: chunked` decode/encode (RFC 9112 §7.1), with trailers,
  chunk extensions and chunks of a chosen size.
- **Message body length** per RFC 9112 §6.3 (`requestFraming`,
  `responseFraming`), and `readRequest`/`readResponse`, which return the
  message with its decoded body **and the bytes that follow it**.
- **Typed errors** (`parseRequestE`, `decodeBodyE`, ...): `Incomplete` is kept
  apart from malformed input, and `limits` bound head size, field count and
  body size.
- **Incremental parser** (`Http.Parser`): feed bytes in pieces of any size and
  get `RequestHead`/`BodyChunk`/`Trailers`/`End` events; no I/O.
- **Request targets** (`parseTarget`, `effectiveUri`, `hostOk`; RFC 9112
  §3.2-3.3) and **connection management** (`keepAlive`, `connectionTokens`,
  `upgradeProtocols`, `expectsContinue`, `stripHopByHop`).
- **URI integration** via vendored [`sml-uri`](https://github.com/sjqtentacles/sml-uri):
  `targetUri` parses a request target into a `Uri.uri`.
- CLI `bin/http` that parses a raw request or response, or decodes a chunked
  body, from stdin.

## API sketch

```sml
type request =
  { method : string, target : string, version : string
  , headers : Headers.headers, body : string }

type response =
  { version : string, status : int, reason : string
  , headers : Headers.headers, body : string }

val parseRequest    : string -> request option
val parseResponse   : string -> response option
val serializeRequest  : request -> string
val serializeResponse : response -> string
(* NONE if a field could break the message, e.g. CR/LF in a header value *)
val serializeRequestChecked  : request -> string option
val serializeResponseChecked : response -> string option
val targetUri       : request -> Uri.uri

val text            : int -> string -> response   (* text/plain helper *)
val html            : string -> response          (* 200 text/html *)
val response        : int -> Headers.headers -> string -> response
val redirect        : string -> response          (* 302 Found + Location *)
val redirectWith    : int -> string -> response

(* request builders (version defaults to HTTP/1.1) *)
val get             : string -> request
val delete          : string -> request
val post            : string -> string -> request   (* target body *)
val put             : string -> string -> request   (* target body *)

(* framing *)
val decodeBody      : Headers.headers -> string -> string option
val decodeChunked   : string -> string option
val encodeChunked   : string -> string
```

The rest of `Http` (see [`http.sig`](lib/github.com/sjqtentacles/sml-http/http.sig)
for the full comments):

```sml
(* typed failures *)
datatype error = Incomplete | BadStartLine | BadVersion | BadStatus
               | BadHeaderName of string | BadHeaderValue of string
               | BadFraming | BadChunk | TooLarge
datatype ('a, 'e) result = Ok of 'a | Err of 'e
val errorToString  : error -> string
val parseRequestE  : string -> (request, error) result
val parseResponseE : string -> (response, error) result
val decodeBodyE    : Headers.headers -> string -> (string, error) result

(* message body length, RFC 9112 6.3 *)
datatype framing = NoBody | Chunked | Length of int | UntilClose | Invalid
val requestFraming  : request -> framing
val responseFraming : {requestMethod : string} -> response -> framing
val hasBothFramingFields : Headers.headers -> bool   (* TE and CL together *)

(* chunked coding with trailers *)
val decodeChunkedFull  : string -> {body : string, trailers : Headers.headers, rest : string} option
val decodeChunkedFullE : string -> ({body : string, trailers : Headers.headers, rest : string}, error) result
val encodeChunkedBy    : int -> string -> string          (* chunks of at most n bytes *)
val encodeChunkedWithTrailers : int -> string -> Headers.headers -> string

(* one message from a buffer, with what follows it *)
type limits = {maxHeadBytes : int, maxHeaders : int, maxBody : int}
val defaultLimits : limits    (* 65536, 100, 2147483647 *)
val noLimits      : limits
val readRequest  : limits -> string -> (request * string, error) result
val readResponse : limits -> {requestMethod : string, eof : bool} -> string
                   -> (response * string, error) result

(* incremental parser *)
structure Parser : sig
  type state
  datatype mode = Request | Response of {requestMethod : string}
  datatype event = RequestHead of request | ResponseHead of response
                 | BodyChunk of string | Trailers of Headers.headers
                 | End | Error of error
  val init     : {limits : limits, expect : mode} -> state
  val feed     : state -> string -> state * event list
  val finish   : state -> event list     (* end of input *)
  val isDone   : state -> bool
  val error    : state -> error option
  val leftover : state -> string         (* bytes after the message *)
end

(* request targets, RFC 9112 3.2-3.3 *)
datatype target = Origin of {path : string, query : string option}
                | Absolute of Uri.uri | Authority of string | Asterisk
val parseTarget   : string -> target option
val requestTarget : request -> target option     (* with the method rules *)
val hostOk        : request -> bool
val effectiveUri  : {scheme : string} -> request -> Uri.uri option

(* connection management *)
val connectionTokens : Headers.headers -> string list
val keepAlive        : {version : string, headers : Headers.headers} -> bool
val upgradeProtocols : request -> string list
val expectsContinue  : request -> bool
val stripHopByHop    : Headers.headers -> Headers.headers
```

`Headers` and `Status`:

```sml
(* Headers *)
val empty : headers            val fromList : (string * string) list -> headers
val toList : headers -> (string * string) list
val get : headers -> string -> string option
val getAll : headers -> string -> string list
val getCombined : headers -> string -> string option   (* not for Set-Cookie *)
val has : headers -> string -> bool
val add : headers -> string -> string -> headers       (* O(1) *)
val set : headers -> string -> string -> headers       (* moves the field to the end *)
val remove : headers -> string -> headers
val isValidName : string -> bool    val isValidValue : string -> bool
val isToken : string -> bool
val size : headers -> int           val names : headers -> string list
val fold : (string * string * 'a -> 'a) -> 'a -> headers -> 'a
val map : (string * string -> string * string) -> headers -> headers
val filter : (string * string -> bool) -> headers -> headers
val equal : headers * headers -> bool
val splitList : string -> string list                  (* RFC 9110 5.6.1 *)
val getList : headers -> string -> string list

(* Status *)
val reason : int -> string          val line : int -> string
val classOf : int -> int
val isInformational : int -> bool   val isSuccess : int -> bool
val isRedirect : int -> bool        val isClientError : int -> bool
val isServerError : int -> bool
val isKnown : int -> bool
val isCacheableByDefault : int -> bool                 (* RFC 9110 15.1 *)
val allowsBody : int -> bool                           (* false for 1xx, 204, 304 *)
```

## Example

```sml
val SOME req = Http.parseRequest "GET /a?b=c HTTP/1.1\r\nHost: x\r\n\r\n"
val "GET"    = #method req
val SOME "x" = Headers.get (#headers req) "host"      (* case-insensitive *)
val [("b","c")] = Uri.queryParams (Http.targetUri req)

val resp = Http.text 200 "hi"
(* "HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\n
    Content-Length: 2\r\n\r\nhi" *)
val out  = Http.serializeResponse resp
```

### Request & response builders

Convenience constructors for common messages. Request builders default the
version to `HTTP/1.1`; `post`/`put` set `Content-Length` from the body.
`redirect` produces a `302 Found` with a `Location` header and
`Content-Length: 0`, and `html` a `200`
`text/html` response.

```sml
Http.serializeRequest (Http.get "/a?b=c")          (* "GET /a?b=c HTTP/1.1\r\n\r\n" *)
Http.serializeRequest (Http.post "/submit" "hello")
  (* "POST /submit HTTP/1.1\r\nContent-Length: 5\r\n\r\nhello" *)
Http.serializeResponse (Http.redirect "/new")      
  (* "...302 Found\r\nLocation: /new\r\nContent-Length: 0\r\n\r\n" *)
Http.serializeResponse (Http.html "<h1>hi</h1>")   (* Content-Type: text/html; charset=utf-8 *)
```

### Reading messages off a connection

`parseRequest` takes everything after the head as the body. `readRequest`
applies the body-length rules of RFC 9112 §6.3 and hands back the bytes that
belong to the next message; `Err Incomplete` means "call again with more
bytes", and any other error means the peer sent something malformed.

```sml
val buf = "POST /a HTTP/1.1\r\nContent-Length: 5\r\n\r\nhelloGET /b HTTP/1.1\r\n\r\n"
val Http.Ok (req, rest) = Http.readRequest Http.defaultLimits buf
val "hello" = #body req
val "GET /b HTTP/1.1\r\n\r\n" = rest

val Http.Err Http.Incomplete =
  Http.readRequest Http.defaultLimits "POST /a HTTP/1.1\r\nContent-Length: 5\r\n\r\nhel"
val Http.Err Http.BadFraming =
  Http.readRequest Http.defaultLimits
    "POST /a HTTP/1.1\r\nContent-Length: 5\r\nContent-Length: 6\r\n\r\nhello!"

(* a response needs the method of its request: HEAD, 1xx, 204, 304 have no body *)
val Http.NoBody =
  Http.responseFraming {requestMethod = "HEAD"}
    (Http.response 200 (Headers.fromList [("Content-Length", "10")]) "")
```

When the bytes arrive in pieces, `Http.Parser` does the same reading without
buffering the body:

```sml
val p0 = Http.Parser.init {limits = Http.defaultLimits, expect = Http.Parser.Request}
val (p1, []) = Http.Parser.feed p0 "PUT /f HTTP/1.1\r\nContent-Le"
val (p2, [Http.Parser.RequestHead _, Http.Parser.BodyChunk "ab"]) =
  Http.Parser.feed p1 "ngth: 3\r\n\r\nab"
val (p3, [Http.Parser.BodyChunk "c", Http.Parser.End]) = Http.Parser.feed p2 "cGET"
val "GET" = Http.Parser.leftover p3      (* start of the next message *)
```

Whatever way the input is cut, the events are the same, except that body data
may be divided differently among `BodyChunk` events.

### Targets, Host and connection handling

```sml
val SOME r = Http.parseRequest
  "GET /docs?page=2 HTTP/1.1\r\nHost: example.org:8080\r\nConnection: close\r\n\r\n"
val SOME (Http.Origin {path = "/docs", query = SOME "page=2"}) = Http.requestTarget r
val true  = Http.hostOk r                 (* exactly one Host field *)
val SOME u = Http.effectiveUri {scheme = "https"} r
val "https://example.org:8080/docs?page=2" = Uri.toString u
val false = Http.keepAlive {version = #version r, headers = #headers r}

val SOME (Http.Authority "example.com:443") = Http.parseTarget "example.com:443"
val ["gzip", "br;q=0.5"] =
  Headers.getList (Headers.fromList [("Accept-Encoding", "gzip, br;q=0.5")]) "accept-encoding"
```

## Leniencies

The parsers accept a little more than the strict grammar, as RFC 9112 allows a
recipient to. Each of these is normalized on the way in, so re-serializing
such a message gives the canonical form and not the original bytes:

| Accepted | Serialized back as | RFC 9112 |
|---|---|---|
| a bare LF as a line terminator in the head (start line and header fields) | CRLF | §2.2 |
| no space, or any run of spaces and horizontal tabs, around a field value (`Host:x`, `Host:  x `) | `Host: x` | §5.1 |
| an empty reason phrase, with or without the space before it (`HTTP/1.1 204`) | `HTTP/1.1 204 ` | §4 |
| leading zeros in `Content-Length` and in chunk sizes | kept as received | §6.2, §7.1 |
| a status code with leading zeros (`007`) | `7` | §4 |
| a repeated `Content-Length` whose values are all the same | kept as received | §6.3 |
| `Transfer-Encoding` together with `Content-Length` (`Transfer-Encoding` wins; test with `hasBothFramingFields` to refuse it) | kept as received | §6.3 |

Not accepted, although a recipient could: an empty line before the start
line (§2.2), folded header lines (§5.2), whitespace before the colon (§5.1).
The serializers write exactly the record they are given, so a message that was
parsed from canonical bytes comes back byte-for-byte.

Only SP and HTAB count as whitespace around a field value or a list member
(RFC 9110 §5.6.3). A vertical tab or form feed stays in the value, so
`Transfer-Encoding: <VT>chunked` and `Content-Length: <FF>3` are unusable
framing (`BadFraming`, `Invalid`, `NONE` from `decodeBody`) and not `chunked`
or `3`.

Chunked framing is read in two ways:

- `readRequest`, `readResponse`, `decodeChunkedFull`, `decodeBodyE` and
  `Http.Parser` follow the grammar of §7.1: every line of the coding ends with
  CRLF (a bare LF is `BadChunk`; §2.2 allows it for the start line and the
  fields, not for chunks), and chunk extensions are checked against §7.1.1,
  with whitespace allowed around `;` and `=` and no control characters in a
  quoted value. Use these for input that is not trusted.
- the older `decodeChunked` and `decodeBody` accept a bare LF anywhere in the
  coding and ignore everything after the first `;` on a chunk-size line.

An HTTP/1.0 message with a `Transfer-Encoding` field has faulty framing
(§6.1): `requestFraming`/`responseFraming` give `Invalid`, the readers give
`BadFraming`, and `keepAlive` is `false`. `stripHopByHop` removes
`Content-Length` along with `Transfer-Encoding` when both were received (§6.3).

All readers take time linear in the input: 500,000 one-byte chunks in one
buffer, or a 1 MiB head fed to `Http.Parser` one byte at a time, are read in
well under a second.

## CLI

```
$ printf 'GET /a?b=c HTTP/1.1\r\nHost: x\r\n\r\n' | ./bin/http parse-req
method: GET
target: /a?b=c
version: HTTP/1.1
header: Host = x
body-bytes: 0

$ printf 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n0\r\n\r\n' | ./bin/http parse-resp
version: HTTP/1.1
status: 200
reason: OK
header: Transfer-Encoding = chunked
body-bytes: 4

$ printf '4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n' | ./bin/http dechunk
Wikipedia
```

`parse-req` and `parse-resp` apply the framing rules, so `body-bytes` is the
decoded body and a `trailing-bytes` line appears when more input follows the
message. `parse-resp` takes the request method as an optional argument
(`parse-resp HEAD`). On malformed input they print `error: ...` to stderr and
exit with status 1.

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make cli         # build bin/http (MLton)
make example     # build + run the demo
```

**837 deterministic checks**, green under both compilers.

Numeric fields parsed from untrusted messages (response status code,
`Content-Length`, chunk size) must be digits only and at most 2147483647, so an
invalid or oversized value returns `NONE` instead of raising `Overflow`. This matters because on this toolchain MLton's `Int` is 32-bit and
Poly/ML's is 63-bit (both fixed width; only `IntInf` is arbitrary precision),
so an unchecked parse would crash on MLton and diverge from Poly/ML.

## Demo

[`examples/demo.sml`](examples/demo.sml) builds, serializes, and parses fixed
HTTP/1.1 messages, shows chunked encoding, reads messages with their framing,
drives the incremental parser and works out an effective request URI. It is pure string processing, so
the output is identical on every run and on both compilers (wire CRLF is shown
as plain newlines for readability). Run it with:

```
$ make example
GET request:
GET /search?q=ml&lang=sml HTTP/1.1
Host: example.com
Accept: text/html


POST request (Content-Length set by Http.post):
POST /submit HTTP/1.1
Content-Length: 17

name=ml&year=2026
200 response (Http.text):
HTTP/1.1 200 OK
Content-Type: text/plain; charset=utf-8
Content-Length: 13

Hello, world

Parse a request from the wire:
  method=GET target=/a/b?x=1 path=/a/b query=x=1 Host=h.example

encodeChunked "Hello, world":
c
Hello, world
0


readRequest (body found by RFC 9112 6.3, rest returned):
  POST /a body="hello" rest="GET /b HTTP/1.1\r\n\r\n"
  POST /c body="Wikipedia" rest=""
  error: incomplete message
  error: bad message framing
  error: bad HTTP version

decodeChunkedFull keeps trailers and the bytes after the body:
  body=abc X-Sum=6 rest=NEXT

encodeChunkedBy 5 "Hello, world":
5
Hello
5
, wor
2
ld
0


Parser.feed, three pieces of one response:
  fed 29 bytes: []
  fed 23 bytes: [ResponseHead 200, BodyChunk "Wi"]
  fed 9 bytes: [BodyChunk "ki", End]

Effective request URI and connection handling:
  uri=https://example.org:8080/docs?page=2
  hostOk=true keepAlive=true upgrade=websocket
  Accept members: text/html;q=0.9 | "a, b"
  forwarded fields: Host,Accept
  451 is "Unavailable For Legal Reasons", 204 allows a body: false
```

## Installation

Add to your `sml.pkg`:

```
require {
  github.com/sjqtentacles/sml-http
}
```

then `smlpkg sync`, or vendor it under `lib/github.com/sjqtentacles/sml-http/`
and reference its `sml-http.mlb`.

## Layout

```
lib/github.com/sjqtentacles/
  sml-http/
    headers.{sig,sml}   case-insensitive header multimap
    status.{sig,sml}    status codes + reason phrases
    http.{sig,sml}      request/response records, parse/serialize, framing
    sources.mlb sml-http.mlb
  sml-uri/              vendored dependency (committed)
bin/http.{sml,mlb}      CLI
test/                   Harness suite (837 checks)
```

## Vendoring

`sml-uri` is committed under `lib/github.com/sjqtentacles/sml-uri/` so `make`
needs no network. Rebuild the vendored copy with `smlpkg sync` if you bump the
dependency.

## License

MIT. See [LICENSE](LICENSE).
