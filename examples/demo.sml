(* demo.sml - build, serialize and parse fixed HTTP/1.1 messages (RFC
   9110/9112) as pure values. Everything is string processing, so the output is
   identical on every run and on both compilers. Wire form uses CRLF line
   endings; for readable, stable output the demo strips the CR before printing
   (the bytes themselves are still proper CRLF). No reals are involved. *)

(* Show wire text with CR removed so each CRLF renders as a single newline. *)
fun wire s = String.translate (fn #"\r" => "" | c => String.str c) s

val getReq =
  { method = "GET", target = "/search?q=ml&lang=sml", version = "HTTP/1.1"
  , headers = Headers.fromList [("Host", "example.com"), ("Accept", "text/html")]
  , body = "" }
val () = print "GET request:\n"
val () = print (wire (Http.serializeRequest getReq))

val postReq = Http.post "/submit" "name=ml&year=2026"
val () = print "\nPOST request (Content-Length set by Http.post):\n"
val () = print (wire (Http.serializeRequest postReq))

val resp = Http.text 200 "Hello, world\n"
val () = print "\n200 response (Http.text):\n"
val () = print (wire (Http.serializeResponse resp))

val () = print "\nParse a request from the wire:\n"
val () =
  case Http.parseRequest "GET /a/b?x=1 HTTP/1.1\r\nHost: h.example\r\n\r\n" of
      SOME r =>
        let val u = Http.targetUri r
        in print ("  method=" ^ #method r ^ " target=" ^ #target r
                  ^ " path=" ^ #path u
                  ^ " query=" ^ (case #query u of SOME q => q | NONE => "")
                  ^ " Host=" ^ (case Headers.get (#headers r) "host" of SOME h => h | NONE => "?")
                  ^ "\n")
        end
    | NONE => print "  <malformed>\n"

val () = print "\nencodeChunked \"Hello, world\":\n"
val () = print (wire (Http.encodeChunked "Hello, world"))

(* ---- framing, typed errors, and what follows a message ---- *)

fun showRead r =
  case r of
      Http.Ok (req : Http.request, rest) =>
        "  " ^ #method req ^ " " ^ #target req ^ " body=\"" ^ String.toString (#body req)
        ^ "\" rest=\"" ^ String.toString rest ^ "\"\n"
    | Http.Err e => "  error: " ^ Http.errorToString e ^ "\n"

val () = print "\nreadRequest (body found by RFC 9112 6.3, rest returned):\n"
val () = print (showRead (Http.readRequest Http.defaultLimits
  "POST /a HTTP/1.1\r\nContent-Length: 5\r\n\r\nhelloGET /b HTTP/1.1\r\n\r\n"))
val () = print (showRead (Http.readRequest Http.defaultLimits
  "POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n"))
val () = print (showRead (Http.readRequest Http.defaultLimits
  "POST /a HTTP/1.1\r\nContent-Length: 5\r\n\r\nhel"))
val () = print (showRead (Http.readRequest Http.defaultLimits
  "POST /a HTTP/1.1\r\nContent-Length: 5\r\nContent-Length: 6\r\n\r\nhello!"))
val () = print (showRead (Http.readRequest Http.defaultLimits
  "GET /\r\nHost: x\r\n\r\n"))

val () = print "\ndecodeChunkedFull keeps trailers and the bytes after the body:\n"
val () =
  case Http.decodeChunkedFull "3\r\nabc\r\n0\r\nX-Sum: 6\r\n\r\nNEXT" of
      SOME { body, trailers, rest } =>
        print ("  body=" ^ body ^ " X-Sum="
               ^ (case Headers.get trailers "x-sum" of SOME v => v | NONE => "?")
               ^ " rest=" ^ rest ^ "\n")
    | NONE => print "  <malformed>\n"

val () = print "\nencodeChunkedBy 5 \"Hello, world\":\n"
val () = print (wire (Http.encodeChunkedBy 5 "Hello, world"))

(* ---- the incremental parser: feed bytes as they arrive ---- *)

fun showEvent ev =
  case ev of
      Http.Parser.RequestHead r => "RequestHead " ^ #method r ^ " " ^ #target r
    | Http.Parser.ResponseHead r => "ResponseHead " ^ Int.toString (#status r)
    | Http.Parser.BodyChunk s => "BodyChunk \"" ^ String.toString s ^ "\""
    | Http.Parser.Trailers hs => "Trailers " ^ Int.toString (Headers.size hs)
    | Http.Parser.End => "End"
    | Http.Parser.Error e => "Error " ^ Http.errorToString e

val () = print "\nParser.feed, three pieces of one response:\n"
val () =
  let
    val pieces = [ "HTTP/1.1 200 OK\r\nTransfer-Enc"
                 , "oding: chunked\r\n\r\n4\r\nWi"
                 , "ki\r\n0\r\n\r\n" ]
    val start = Http.Parser.init { limits = Http.defaultLimits
                                 , expect = Http.Parser.Response { requestMethod = "GET" } }
    fun loop _ [] = ()
      | loop st (p :: ps) =
          let val (st, evs) = Http.Parser.feed st p
          in print ("  fed " ^ Int.toString (String.size p) ^ " bytes: ["
                    ^ String.concatWith ", " (List.map showEvent evs) ^ "]\n")
           ; loop st ps
          end
  in
    loop start pieces
  end

(* ---- targets, connection handling, header lists ---- *)

val () = print "\nEffective request URI and connection handling:\n"
val () =
  case Http.parseRequest
         "GET /docs?page=2 HTTP/1.1\r\nHost: example.org:8080\r\nConnection: keep-alive, Upgrade\r\nUpgrade: websocket\r\nAccept: text/html;q=0.9, \"a, b\"\r\n\r\n" of
      SOME r =>
        ( print ("  uri=" ^ (case Http.effectiveUri { scheme = "https" } r of
                                 SOME u => Uri.toString u | NONE => "?") ^ "\n")
        ; print ("  hostOk=" ^ Bool.toString (Http.hostOk r)
                 ^ " keepAlive=" ^ Bool.toString (Http.keepAlive { version = #version r, headers = #headers r })
                 ^ " upgrade=" ^ String.concatWith "," (Http.upgradeProtocols r) ^ "\n")
        ; print ("  Accept members: " ^ String.concatWith " | " (Headers.getList (#headers r) "accept") ^ "\n")
        ; print ("  forwarded fields: "
                 ^ String.concatWith "," (Headers.names (Http.stripHopByHop (#headers r))) ^ "\n") )
    | NONE => print "  <malformed>\n"

val () = print ("  451 is \"" ^ Status.reason 451 ^ "\", 204 allows a body: "
                ^ Bool.toString (Status.allowsBody 204) ^ "\n")
