(* Tests for sml-http. *)

structure HttpTests =
struct
  open Harness

  fun run () =
    let
      val () = section "headers (case-insensitive)"
      val h = Headers.fromList [("Host", "x"), ("Set-Cookie", "a=1"), ("Set-Cookie", "b=2")]
      val () = checkBool "get case-insensitive" (true, Headers.get h "host" = SOME "x")
      val () = checkBool "get exact case" (true, Headers.get h "Host" = SOME "x")
      val () = checkBool "missing" (true, Headers.get h "Accept" = NONE)
      val () = checkBool "getAll duplicates" (true, Headers.getAll h "set-cookie" = ["a=1", "b=2"])
      val () = checkBool "getCombined" (true, Headers.getCombined h "set-cookie" = SOME "a=1, b=2")
      val () = checkBool "has" (true, Headers.has h "HOST")
      val () = checkBool "add appends"
                 (true, Headers.getAll (Headers.add h "X" "1") "x" = ["1"])
      val () = checkBool "set replaces"
                 (true, Headers.getAll (Headers.set h "Set-Cookie" "z=9") "set-cookie" = ["z=9"])
      val () = checkBool "remove"
                 (true, Headers.get (Headers.remove h "Host") "host" = NONE)

      val () = section "status table"
      val () = checkString "200" ("OK", Status.reason 200)
      val () = checkString "404" ("Not Found", Status.reason 404)
      val () = checkString "418" ("I'm a teapot", Status.reason 418)
      val () = checkString "unknown" ("Unknown", Status.reason 299)
      val () = checkString "line" ("404 Not Found", Status.line 404)
      val () = checkBool "isSuccess 204" (true, Status.isSuccess 204)
      val () = checkBool "isServerError 503" (true, Status.isServerError 503)
      val () = checkBool "isRedirect 301" (true, Status.isRedirect 301)
      val () = checkBool "isClientError 400" (true, Status.isClientError 400)

      val () = section "request parsing"
      val req = valOf (Http.parseRequest "GET /a?b=c HTTP/1.1\r\nHost: x\r\nAccept: */*\r\n\r\n")
      val () = checkString "method" ("GET", #method req)
      val () = checkString "target" ("/a?b=c", #target req)
      val () = checkString "version" ("HTTP/1.1", #version req)
      val () = checkBool "header host" (true, Headers.get (#headers req) "host" = SOME "x")
      val () = checkBool "uri path" (true, #path (Http.targetUri req) = "/a")
      val () = checkBool "uri query" (true, Uri.queryParams (Http.targetUri req) = [("b","c")])

      val () = section "request with body"
      val req2 = valOf (Http.parseRequest "POST /submit HTTP/1.1\r\nContent-Length: 5\r\n\r\nhello")
      val () = checkString "body" ("hello", #body req2)
      val () = checkBool "decodeBody content-length"
                 (true, Http.decodeBody (#headers req2) (#body req2) = SOME "hello")

      val () = section "request serialize round-trip"
      val msg = "GET / HTTP/1.1\r\nHost: example.com\r\n\r\n"
      val () = checkString "round-trip"
                 (msg, Http.serializeRequest (valOf (Http.parseRequest msg)))

      val () = section "response"
      val resp = Http.text 200 "hi"
      val () = checkString "serialize text response"
                 ("HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 2\r\n\r\nhi",
                  Http.serializeResponse resp)
      val respParsed = valOf (Http.parseResponse "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n")
      val () = checkInt "parsed status" (404, #status respParsed)
      val () = checkString "parsed reason" ("Not Found", #reason respParsed)

      val () = section "chunked transfer-coding"
      (* "Wikipedia in\r\n\r\nchunks." style example, simplified *)
      val chunkedMsg = "4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n"
      val () = checkBool "decodeChunked" (true, Http.decodeChunked chunkedMsg = SOME "Wikipedia")
      val () = checkBool "decodeChunked empty" (true, Http.decodeChunked "0\r\n\r\n" = SOME "")
      val () = checkBool "encode/decode chunked round-trip"
                 (true, Http.decodeChunked (Http.encodeChunked "Hello, chunked world!") = SOME "Hello, chunked world!")
      val () = checkBool "decodeBody honors Transfer-Encoding chunked"
                 (true, Http.decodeBody (Headers.fromList [("Transfer-Encoding", "chunked")]) chunkedMsg = SOME "Wikipedia")
      (* chunk extension on the size line is ignored *)
      val () = checkBool "chunk extension ignored"
                 (true, Http.decodeChunked "4;ext=1\r\nWiki\r\n0\r\n\r\n" = SOME "Wiki")

      val () = section "malformed input"
      val () = checkBool "bad start line" (true, not (isSome (Http.parseRequest "garbage\r\n\r\n")))
      val () = checkBool "non-numeric status" (true, not (isSome (Http.parseResponse "HTTP/1.1 abc X\r\n\r\n")))

      val () = section "request builders"
      val rg = Http.get "/a?b=c"
      val () = checkString "get method" ("GET", #method rg)
      val () = checkString "get target" ("/a?b=c", #target rg)
      val () = checkString "get version" ("HTTP/1.1", #version rg)
      val () = checkString "get serialize" ("GET /a?b=c HTTP/1.1\r\n\r\n", Http.serializeRequest rg)
      val rp = Http.post "/submit" "hello"
      val () = checkString "post method" ("POST", #method rp)
      val () = checkString "post body" ("hello", #body rp)
      val () = checkBool "post Content-Length"
                 (true, Headers.get (#headers rp) "content-length" = SOME "5")
      val () = checkString "post serialize"
                 ("POST /submit HTTP/1.1\r\nContent-Length: 5\r\n\r\nhello", Http.serializeRequest rp)
      val rpu = Http.put "/x" "ab"
      val () = checkBool "put Content-Length"
                 (true, Headers.get (#headers rpu) "content-length" = SOME "2")
      val () = checkString "delete method" ("DELETE", #method (Http.delete "/x"))

      val () = section "response builders"
      val rr = Http.redirect "/new"
      val () = checkInt "redirect status" (302, #status rr)
      val () = checkString "redirect reason" ("Found", #reason rr)
      val () = checkBool "redirect Location"
                 (true, Headers.get (#headers rr) "location" = SOME "/new")
      val () = checkString "redirect serialize"
                 ("HTTP/1.1 302 Found\r\nLocation: /new\r\n\r\n", Http.serializeResponse rr)
      val () = checkInt "redirectWith 301" (301, #status (Http.redirectWith 301 "/p"))
      val rh = Http.html "<h1>hi</h1>"
      val () = checkInt "html status" (200, #status rh)
      val () = checkString "html body" ("<h1>hi</h1>", #body rh)
      val () = checkBool "html Content-Type"
                 (true, Headers.get (#headers rh) "content-type" = SOME "text/html; charset=utf-8")
      val () = checkString "html serialize"
                 ("HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: 11\r\n\r\n<h1>hi</h1>",
                  Http.serializeResponse rh)

      (* Oversized untrusted numeric input must return NONE (documented
         failure), never raise Overflow. On this toolchain MLton's Int is
         32-bit and Poly/ML's is 63-bit, so an unchecked Int.fromString would
         crash on MLton and diverge from Poly/ML. These inputs sit past 2^31
         (2147483648) and a 12-digit value, so both compilers must agree. *)
      val () = section "integer overflow (untrusted numeric input)"
      (* Map a parse to its status (or a sentinel) so a raise surfaces as a
         clean FAIL rather than aborting the binary; the record itself is not
         an equality type (headers), so compare via the status field. *)
      fun safeStatus s = (case Http.parseResponse s of
                              SOME r => SOME (#status r) | NONE => NONE) handle _ => SOME ~1
      val () = checkBool "status code just over 2^31 -> NONE"
                 (true, safeStatus "HTTP/1.1 2147483648 Big\r\n\r\n" = NONE)
      val () = checkBool "status code 12 digits -> NONE"
                 (true, safeStatus "HTTP/1.1 999999999999 Big\r\n\r\n" = NONE)
      val () = checkBool "normal status still parses"
                 (true, safeStatus "HTTP/1.1 200 OK\r\n\r\n" = SOME 200)
      fun safeBody hdr raw = (Http.decodeBody (Headers.fromList [("Content-Length", hdr)]) raw)
                             handle _ => SOME "RAISED"
      val () = checkBool "Content-Length just over 2^31 -> NONE"
                 (true, safeBody "2147483648" "hi" = NONE)
      val () = checkBool "Content-Length 12 digits -> NONE"
                 (true, safeBody "999999999999" "hi" = NONE)
      val () = checkBool "normal Content-Length still decodes"
                 (true, safeBody "2" "hi" = SOME "hi")
    in
      ()
    end
end
