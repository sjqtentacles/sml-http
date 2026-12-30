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
                 ("HTTP/1.1 302 Found\r\nLocation: /new\r\nContent-Length: 0\r\n\r\n",
                  Http.serializeResponse rr)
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

      (* A raise shows up as a value no test expects, not as a crash. *)
      fun body fields raw =
        Http.decodeBody (Headers.fromList fields) raw handle _ => SOME "RAISED"
      fun chunks s = Http.decodeChunked s handle _ => SOME "RAISED"
      fun reqOk s = isSome (Http.parseRequest s) handle _ => true
      fun respOk s = isSome (Http.parseResponse s) handle _ => true
      fun withLine l = "GET / HTTP/1.1\r\nA: 1\r\n" ^ l ^ "\r\n\r\n"

      val () = section "numbers are digits only"
      val () = checkBool "Content-Length -1" (true, body [("Content-Length", "-1")] "hi" = NONE)
      val () = checkBool "Content-Length ~1" (true, body [("Content-Length", "~1")] "hi" = NONE)
      val () = checkBool "Content-Length +2" (true, body [("Content-Length", "+2")] "hi" = NONE)
      val () = checkBool "Content-Length 2abc" (true, body [("Content-Length", "2abc")] "hi" = NONE)
      val () = checkBool "Content-Length empty" (true, body [("Content-Length", "")] "hi" = NONE)
      val () = checkBool "Content-Length 0" (true, body [("Content-Length", "0")] "hi" = SOME "")
      val () = checkBool "Content-Length past the end" (true, body [("Content-Length", "3")] "hi" = NONE)
      val () = checkBool "parseContentLength max"
                 (true, Http.parseContentLength "2147483647" = SOME 2147483647)
      val () = checkBool "parseContentLength max + 1"
                 (true, Http.parseContentLength "2147483648" = NONE)
      val () = checkBool "status -200" (false, respOk "HTTP/1.1 -200 X\r\n\r\n")
      val () = checkBool "status 20" (false, respOk "HTTP/1.1 20 X\r\n\r\n")
      val () = checkBool "status 2000" (false, respOk "HTTP/1.1 2000 X\r\n\r\n")
      val () = checkBool "status 20x" (false, respOk "HTTP/1.1 20x X\r\n\r\n")

      val () = section "chunk sizes"
      val () = checkBool "size 80000000" (true, chunks "80000000\r\n" = NONE)
      val () = checkBool "size 7fffffff" (true, chunks "7fffffff\r\n" = NONE)
      val () = checkBool "size ffffffffffffffffff" (true, chunks "ffffffffffffffffff\r\n" = NONE)
      val () = checkBool "parseChunkSize max"
                 (true, Http.parseChunkSize "7FFFffff;x=y" = SOME 2147483647)
      val () = checkBool "parseChunkSize max + 1" (true, Http.parseChunkSize "80000000" = NONE)
      val () = checkBool "parseChunkSize -1" (true, Http.parseChunkSize "-1" = NONE)
      val () = checkBool "parseChunkSize empty" (true, Http.parseChunkSize ";x" = NONE)

      val () = section "chunk delimiters"
      val () = checkBool "no CRLF after chunk data"
                 (true, chunks "4\r\nWiki5\r\npedia\r\n0\r\n\r\n" = NONE)
      val () = checkBool "chunk data longer than its size"
                 (true, chunks "4\r\nWikis\r\n0\r\n\r\n" = NONE)
      val () = checkBool "no final empty line" (true, chunks "0\r\n" = NONE)
      val () = checkBool "trailer without final empty line" (true, chunks "0\r\nA: 1\r\n" = NONE)
      val () = checkBool "trailer dropped"
                 (true, chunks "4\r\nWiki\r\n0\r\nA: 1\r\n\r\n" = SOME "Wiki")
      val () = checkBool "bad trailer" (true, chunks "4\r\nWiki\r\n0\r\nA 1\r\n\r\n" = NONE)
      val () = checkBool "bare LF accepted" (true, chunks "4\nWiki\n0\n\n" = SOME "Wiki")
      val whole = "4\r\nWiki\r\n5;e=1\r\npedia\r\n0\r\nA: 1\r\n\r\n"
      val () = checkBool "every truncation is NONE"
                 (true, List.all (fn n => chunks (String.substring (whole, 0, n)) = NONE)
                          (List.tabulate (String.size whole, fn n => n)))

      val () = section "framing headers"
      val wiki = "4\r\nWiki\r\n0\r\n\r\n"
      fun te vs = body (List.map (fn v => ("Transfer-Encoding", v)) vs) wiki
      fun cl vs = body (List.map (fn v => ("Content-Length", v)) vs) "hello"
      val () = checkBool "gzip then chunked, two lines" (true, te ["gzip", "chunked"] = SOME "Wiki")
      val () = checkBool "gzip then chunked, one line" (true, te ["gzip, Chunked"] = SOME "Wiki")
      val () = checkBool "xchunked" (true, te ["xchunked"] = NONE)
      val () = checkBool "chunked not last" (true, te ["chunked, gzip"] = NONE)
      val () = checkBool "chunked twice" (true, te ["chunked", "chunked"] = NONE)
      val () = checkBool "chunked among others twice" (true, te ["chunked, gzip, chunked"] = NONE)
      val () = checkBool "no chunked: until close" (true, te ["gzip"] = SOME wiki)
      val () = checkBool "no chunked overrides Content-Length"
                 (true, body [("Transfer-Encoding", "gzip"), ("Content-Length", "1")] "hello"
                        = SOME "hello")
      val () = checkBool "empty Transfer-Encoding" (true, te [""] = SOME wiki)
      val () = checkBool "Transfer-Encoding overrides Content-Length"
                 (true, body [("Content-Length", "1"), ("Transfer-Encoding", "chunked")] wiki
                        = SOME "Wiki")
      val () = checkBool "Content-Length lines differ" (true, cl ["5", "2"] = NONE)
      val () = checkBool "Content-Length members differ" (true, cl ["5, 2"] = NONE)
      val () = checkBool "Content-Length repeated" (true, cl ["2", "2, 2"] = SOME "he")

      val () = section "end of the head"
      fun split s =
        case Http.parseRequest s of
            SOME r => SOME (Headers.toList (#headers r), #body r)
          | NONE => NONE
      val () = checkBool "LF LF before CRLF CRLF"
                 (true, split "GET / HTTP/1.1\nHost: x\n\na: b\r\n\r\ncd"
                        = SOME ([("Host", "x")], "a: b\r\n\r\ncd"))
      val () = checkBool "CRLF then bare LF"
                 (true, split "GET / HTTP/1.1\r\nA: 1\n\nB: 2\r\n\r\nbody"
                        = SOME ([("A", "1")], "B: 2\r\n\r\nbody"))
      val () = checkBool "bare LF then CRLF"
                 (true, split "GET / HTTP/1.1\nA: 1\n\r\nbody" = SOME ([("A", "1")], "body"))
      val () = checkBool "no headers" (true, split "GET / HTTP/1.1\r\n\r\nb" = SOME ([], "b"))
      val () = checkBool "no empty line" (false, reqOk "GET / HTTP/1.1\r\nHost: x")
      val () = checkBool "no empty line, last line ended" (false, reqOk "GET / HTTP/1.1\r\nHost: x\r\n")
      val () = checkBool "response without empty line" (false, respOk "HTTP/1.1 200 OK\r\n")
      val () = checkBool "empty input" (false, reqOk "")

      val () = section "start line"
      val () = checkBool "no version" (false, reqOk "GET /\r\n\r\n")
      val () = checkBool "two spaces" (false, reqOk "GET  / HTTP/1.1\r\n\r\n")
      val () = checkBool "extra field" (false, reqOk "GET / x HTTP/1.1\r\n\r\n")
      val () = checkBool "trailing space" (false, reqOk "GET / HTTP/1.1 \r\n\r\n")
      val () = checkBool "tab in target" (false, reqOk "GET /\ta HTTP/1.1\r\n\r\n")
      val () = checkBool "method not a token" (false, reqOk "G(T / HTTP/1.1\r\n\r\n")
      val () = checkBool "lower-case http" (false, reqOk "GET / http/1.1\r\n\r\n")
      val () = checkBool "version HTTP/1.10" (false, reqOk "GET / HTTP/1.10\r\n\r\n")
      val () = checkBool "HTTP/1.0" (true, reqOk "GET / HTTP/1.0\r\n\r\n")
      val () = checkBool "OPTIONS *" (true, reqOk "OPTIONS * HTTP/1.1\r\n\r\n")
      val () = checkBool "response version" (false, respOk "HTTP 200 OK\r\n\r\n")
      val () = checkBool "empty reason" (true, respOk "HTTP/1.1 200 \r\n\r\n")
      val () = checkBool "reason with spaces kept"
                 (true, Option.map #reason (Http.parseResponse "HTTP/1.1 404 Not  Found\r\n\r\n")
                        = SOME "Not  Found")

      val () = section "header lines"
      val () = checkBool "space before colon" (false, reqOk (withLine "Host : x"))
      val () = checkBool "empty name" (false, reqOk (withLine ": x"))
      val () = checkBool "folded line with colon" (false, reqOk (withLine " b: c"))
      val () = checkBool "folded line, tab" (false, reqOk (withLine "\tb: c"))
      val () = checkBool "bare CR in value" (false, reqOk (withLine "b: c\rd"))
      val () = checkBool "NUL in value" (false, reqOk (withLine "b: c\000d"))
      val () = checkBool "empty value" (true, reqOk (withLine "b:"))
      val () = checkBool "every token character"
                 (true, reqOk (withLine "!#$%&'*+-.^_`|~09azAZ: x"))

      val () = section "checked serializers"
      val split1 = Http.redirect "/x\r\nSet-Cookie: a=b"
      val () = checkBool "CRLF in Location" (true, Http.serializeResponseChecked split1 = NONE)
      val () = checkBool "status ~1"
                 (false, Http.checkResponse (Http.response ~1 Headers.empty ""))
      val () = checkBool "status 99 and 1000"
                 (false, Http.checkResponse (Http.response 99 Headers.empty "")
                         orelse Http.checkResponse (Http.response 1000 Headers.empty ""))
      val () = checkBool "CR in reason"
                 (false, Http.checkResponse
                    { version = "HTTP/1.1", status = 200, reason = "a\rb"
                    , headers = Headers.empty, body = "" })
      val () = checkBool "bad header name"
                 (false, Http.checkResponse (Http.response 200 (Headers.fromList [("a b", "c")]) ""))
      val () = checkBool "good response"
                 (true, Http.serializeResponseChecked resp = SOME (Http.serializeResponse resp))
      val () = checkBool "CRLF in target" (true, Http.serializeRequestChecked (Http.get "/\r\nA: b") = NONE)
      val () = checkBool "space in target" (false, Http.checkRequest (Http.get "/a b"))
      val () = checkBool "good request"
                 (true, Http.serializeRequestChecked rp = SOME (Http.serializeRequest rp))
      val () = checkBool "isValidName" (true, Headers.isValidName "X-A_1")
      val () = checkBool "isValidName empty" (false, Headers.isValidName "")
      val () = checkBool "isValidValue" (true, Headers.isValidValue "a\tb \200")
      val () = checkBool "isValidValue LF" (false, Headers.isValidValue "a\nb")
    in
      ()
    end
end
