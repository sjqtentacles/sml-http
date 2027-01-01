(* More tests for sml-http: the parts of the first API that test.sml does not
   reach, and everything added later (list-valued headers, the status
   registry, typed errors, RFC 9112 6.3 framing, chunked trailers, limits,
   the incremental parser, request targets, connection management).

   The message corpus was written for this file from the grammar and the
   requirements of RFC 9112 sections 2 to 7; RFC 9112 has no published test
   vectors. The chunked example "Wikipedia in chunks" is the usual
   illustration of the coding. *)

structure HttpTests2 =
struct
  open Harness

  (* ---- printing, so that a failure shows both values ---- *)

  fun esc s = String.toString s

  fun showHeaders hs =
    String.concatWith "," (List.map (fn (k, v) => esc k ^ "=" ^ esc v) (Headers.toList hs))

  fun showReq ({ method, target, version, headers, body } : Http.request) =
    String.concat [method, " ", esc target, " ", version, " [", showHeaders headers,
                   "] \"", esc body, "\""]

  fun showResp ({ version, status, reason, headers, body } : Http.response) =
    String.concat [version, " ", Int.toString status, " ", esc reason, " [",
                   showHeaders headers, "] \"", esc body, "\""]

  fun showErr e =
    case e of
        Http.Incomplete => "Incomplete"
      | Http.BadStartLine => "BadStartLine"
      | Http.BadVersion => "BadVersion"
      | Http.BadStatus => "BadStatus"
      | Http.BadHeaderName s => "BadHeaderName(" ^ esc s ^ ")"
      | Http.BadHeaderValue s => "BadHeaderValue(" ^ esc s ^ ")"
      | Http.BadFraming => "BadFraming"
      | Http.BadChunk => "BadChunk"
      | Http.TooLarge => "TooLarge"

  fun showReadReq r =
    case r of
        Http.Ok (req, rest) => showReq req ^ " + \"" ^ esc rest ^ "\""
      | Http.Err e => showErr e

  fun showReadResp r =
    case r of
        Http.Ok (resp, rest) => showResp resp ^ " + \"" ^ esc rest ^ "\""
      | Http.Err e => showErr e

  fun showFraming f =
    case f of
        Http.NoBody => "NoBody"
      | Http.Chunked => "Chunked"
      | Http.Length n => "Length " ^ Int.toString n
      | Http.UntilClose => "UntilClose"
      | Http.Invalid => "Invalid"

  fun showFull r =
    case r of
        Http.Ok {body, trailers, rest} =>
          "\"" ^ esc body ^ "\" [" ^ showHeaders trailers ^ "] + \"" ^ esc rest ^ "\""
      | Http.Err e => showErr e

  fun showStrRes r =
    case r of Http.Ok s => "\"" ^ esc s ^ "\"" | Http.Err e => showErr e

  fun showEvent ev =
    case ev of
        Http.Parser.RequestHead r => "Req(" ^ #method r ^ " " ^ esc (#target r) ^ " ["
                                     ^ showHeaders (#headers r) ^ "])"
      | Http.Parser.ResponseHead r => "Resp(" ^ Int.toString (#status r) ^ " ["
                                      ^ showHeaders (#headers r) ^ "])"
      | Http.Parser.BodyChunk s => "Body(" ^ esc s ^ ")"
      | Http.Parser.Trailers hs => "Trailers(" ^ showHeaders hs ^ ")"
      | Http.Parser.End => "End"
      | Http.Parser.Error e => "Error(" ^ showErr e ^ ")"

  (* Adjacent BodyChunk events joined: the form that must not depend on how
     the input was cut. *)
  fun joinBody evs =
    let
      fun loop [] acc = List.rev acc
        | loop (Http.Parser.BodyChunk a :: Http.Parser.BodyChunk b :: rest) acc =
            loop (Http.Parser.BodyChunk (a ^ b) :: rest) acc
        | loop (ev :: rest) acc = loop rest (ev :: acc)
    in
      loop evs []
    end

  fun showEvents evs = String.concatWith " " (List.map showEvent (joinBody evs))

  (* Feed the pieces in order, then finish if eof. *)
  fun feedAll st pieces eof =
    let
      fun loop st [] acc = (st, acc)
        | loop st (p :: ps) acc =
            let val (st, evs) = Http.Parser.feed st p in loop st ps (acc @ evs) end
      val (st, evs) = loop st pieces []
    in
      (st, if eof then evs @ Http.Parser.finish st else evs)
    end

  fun reqParser limits = Http.Parser.init {limits = limits, expect = Http.Parser.Request}
  fun respParser limits m =
    Http.Parser.init {limits = limits, expect = Http.Parser.Response {requestMethod = m}}

  fun trace st pieces eof = showEvents (#2 (feedAll st pieces eof))

  fun bytes s = List.map String.str (String.explode s)

  (* Every way of cutting s in two, and feeding it byte by byte, gives the
     same events as one piece, and the same isDone, error and leftover. *)
  fun splitsAgree mk eof s =
    let
      fun run pieces =
        let val (st, evs) = feedAll (mk ()) pieces eof
        in String.concat [ showEvents evs, " | ", Bool.toString (Http.Parser.isDone st), " "
                         , case Http.Parser.error st of NONE => "-" | SOME e => showErr e
                         , " ", esc (Http.Parser.leftover st)
                         , if List.exists (fn Http.Parser.BodyChunk "" => true | _ => false) evs
                           then " (empty BodyChunk)" else "" ]
        end
      val whole = run [s]
      val n = String.size s
      fun loop k =
        k > n orelse
        (run [String.substring (s, 0, k), String.extract (s, k, NONE)] = whole
         andalso loop (k + 1))
    in
      loop 0 andalso run (bytes s) = whole
      andalso run (List.concat (List.map (fn b => ["", b]) (bytes s)) @ [""]) = whole
    end

  (* ---- a small deterministic generator (a 31-bit LCG in Word32) ---- *)

  val seed = ref (0w12345 : Word32.word)
  fun next () =
    ( seed := Word32.andb (!seed * 0w1103515245 + 0w12345, 0wx7FFFFFFF)
    ; Word32.toInt (Word32.>> (!seed, 0w8)) )
  fun below n = next () mod n
  fun pick s = String.sub (s, below (String.size s))
  fun genString alphabet maxLen =
    String.implode (List.tabulate (below (maxLen + 1), fn _ => pick alphabet))

  val tokenChars = "abcdefghijklmnopqrstuvwxyzABCDEFXYZ0123456789-_.!~"
  val valueChars = "abcXYZ 012,;=\"/:\t\200\255"
  val targetChars = "abc/?=&%20._-~"
  val bodyChars = "ab\r\n\000 :0\255;"

  fun genHeader () =
    let
      val name = "X" ^ genString tokenChars 8
      (* values are stored trimmed, so generate them with a solid edge *)
      val v = genString valueChars 10
      val value = if v = "" then "" else "v" ^ v ^ "w"
    in
      (name, value)
    end

  fun genHeaders () = List.tabulate (below 5, fn _ => genHeader ())

  fun genRequest () : Http.request =
    let
      val body = genString bodyChars 40
      val method = List.nth (["GET", "POST", "PUT", "DELETE", "PATCH", "M-SEARCH"], below 6)
    in
      { method = method, target = "/" ^ genString targetChars 12, version = "HTTP/1.1"
      , headers = Headers.fromList
                    (genHeaders () @ [("Content-Length", Int.toString (String.size body))]
                     @ genHeaders ())
      , body = body }
    end

  fun genResponse () : Http.response =
    let
      val body = genString bodyChars 40
      val status = List.nth ([200, 201, 302, 404, 500, 599], below 6)
    in
      { version = "HTTP/1.1", status = status, reason = genString "abc XYZ'-" 12
      , headers = Headers.fromList
                    (genHeaders () @ [("Content-Length", Int.toString (String.size body))])
      , body = body }
    end

  fun allOf n f =
    let fun loop i = i >= n orelse (f i andalso loop (i + 1)) in loop 0 end

  val dl = Http.defaultLimits
  fun rd s = showReadReq (Http.readRequest dl s)
  fun rdResp m eof s =
    showReadResp (Http.readResponse dl {requestMethod = m, eof = eof} s)

  fun optIsSome (SOME _) = true | optIsSome NONE = false
  fun resIsOk (Http.Ok _) = true | resIsOk (Http.Err _) = false

  (* ------------------------------------------------------------------ *)

  fun headerTests () =
    let
      val () = section "headers: order and editing"
      val h = Headers.fromList [("Host", "x"), ("Set-Cookie", "a=1"), ("Accept", "*/*"),
                                ("Set-Cookie", "b=2")]
      val () = checkString "empty has no fields" ("", showHeaders Headers.empty)
      val () = checkInt "size of empty" (0, Headers.size Headers.empty)
      val () = checkBool "get on empty" (true, Headers.get Headers.empty "host" = NONE)
      val () = checkString "toList keeps order and case"
                 ("Host=x,Set-Cookie=a=1,Accept=*/*,Set-Cookie=b=2", showHeaders h)
      val () = checkString "add appends at the end"
                 ("Host=x,Set-Cookie=a=1,Accept=*/*,Set-Cookie=b=2,X=1",
                  showHeaders (Headers.add h "X" "1"))
      val () = checkString "add keeps an existing field of that name"
                 ("Host=x,Set-Cookie=a=1,Accept=*/*,Set-Cookie=b=2,host=y",
                  showHeaders (Headers.add h "host" "y"))
      val () = checkString "add twice keeps both in order"
                 ("A=1,B=2", showHeaders (Headers.add (Headers.add Headers.empty "A" "1") "B" "2"))
      val () = checkString "set replaces all and moves to the end"
                 ("Host=x,Accept=*/*,set-cookie=z",
                  showHeaders (Headers.set h "set-cookie" "z"))
      val () = checkString "set adds a missing field"
                 ("Host=x,Set-Cookie=a=1,Accept=*/*,Set-Cookie=b=2,New=1",
                  showHeaders (Headers.set h "New" "1"))
      val () = checkString "remove keeps the others in order"
                 ("Host=x,Accept=*/*", showHeaders (Headers.remove h "SET-COOKIE"))
      val () = checkString "remove of a missing name changes nothing"
                 (showHeaders h, showHeaders (Headers.remove h "nope"))
      val () = checkBool "get returns the first of several"
                 (true, Headers.get h "SET-cookie" = SOME "a=1")
      val () = checkBool "get after add still returns the first"
                 (true, Headers.get (Headers.add h "Host" "y") "host" = SOME "x")
      val () = checkStringList "getAll after add"
                 (["x", "y"], Headers.getAll (Headers.add h "Host" "y") "host")
      val () = checkBool "getCombined of a missing field"
                 (true, Headers.getCombined h "nope" = NONE)
      val () = checkBool "has is false for a missing field" (false, Headers.has h "nope")
      val () = checkString "fromList of toList is the identity"
                 (showHeaders h, showHeaders (Headers.fromList (Headers.toList h)))

      val () = section "headers: size, names, fold, map, filter, equal"
      val () = checkInt "size" (4, Headers.size h)
      val () = checkInt "size after add" (5, Headers.size (Headers.add h "X" "1"))
      val () = checkStringList "names are distinct, in first-seen order and case"
                 (["Host", "Set-Cookie", "Accept"], Headers.names h)
      val () = checkStringList "names folds case"
                 (["a"], Headers.names (Headers.fromList [("a", "1"), ("A", "2")]))
      val () = checkStringList "names of empty" ([], Headers.names Headers.empty)
      val () = checkString "fold visits fields in order"
                 ("Host;Set-Cookie;Accept;Set-Cookie;",
                  Headers.fold (fn (k, _, acc) => acc ^ k ^ ";") "" h)
      val () = checkInt "fold counts value bytes"
                 (10, Headers.fold (fn (_, v, acc) => acc + String.size v) 0 h)
      val () = checkString "map rewrites in place"
                 ("host=X,set-cookie=A=1,accept=*/*,set-cookie=B=2",
                  showHeaders (Headers.map (fn (k, v) => (String.map Char.toLower k,
                                                          String.map Char.toUpper v)) h))
      val () = checkString "filter keeps matching fields in order"
                 ("Set-Cookie=a=1,Set-Cookie=b=2",
                  showHeaders (Headers.filter (fn (k, _) => k = "Set-Cookie") h))
      val () = checkBool "equal to itself" (true, Headers.equal (h, h))
      val () = checkBool "equal ignores the case of names"
                 (true, Headers.equal (Headers.fromList [("host", "x")],
                                       Headers.fromList [("HOST", "x")]))
      val () = checkBool "equal compares values exactly"
                 (false, Headers.equal (Headers.fromList [("host", "x")],
                                        Headers.fromList [("host", "X")]))
      val () = checkBool "equal is order-sensitive"
                 (false, Headers.equal (Headers.fromList [("a", "1"), ("b", "2")],
                                        Headers.fromList [("b", "2"), ("a", "1")]))
      val () = checkBool "equal needs the same length"
                 (false, Headers.equal (h, Headers.add h "X" "1"))
      val () = checkBool "empty equals empty" (true, Headers.equal (Headers.empty, Headers.fromList []))
      val () = checkBool "isToken" (true, Headers.isToken "M-SEARCH")
      val () = checkBool "isToken rejects a space" (false, Headers.isToken "a b")
      val () = checkBool "isToken rejects the empty string" (false, Headers.isToken "")
      val () = checkBool "isToken rejects separators"
                 (true, List.all (fn c => not (Headers.isToken (String.str c)))
                                 (String.explode "()<>@,;:\\\"/[]?={} \t\127\200"))
      val () = checkBool "isToken accepts every tchar"
                 (true, Headers.isToken "!#$%&'*+-.^_`|~09azAZ")

      val () = section "headers: list values (RFC 9110 5.6.1)"
      val () = checkStringList "simple list" (["a", "b", "c"], Headers.splitList "a, b,c")
      val () = checkStringList "whitespace is trimmed" (["a", "b"], Headers.splitList " a \t,\tb ")
      val () = checkStringList "empty members are dropped" (["a", "b"], Headers.splitList ",a,, ,b,")
      val () = checkStringList "empty value" ([], Headers.splitList "")
      val () = checkStringList "only commas" ([], Headers.splitList " , , ")
      val () = checkStringList "comma inside a quoted-string"
                 (["a=\"x, y\"", "b"], Headers.splitList "a=\"x, y\", b")
      val () = checkStringList "escaped quote inside a quoted-string"
                 (["\"a\\\", b\"", "c"], Headers.splitList "\"a\\\", b\", c")
      val () = checkStringList "escaped backslash ends nothing"
                 (["\"a\\\\\"", "b"], Headers.splitList "\"a\\\\\", b")
      val () = checkStringList "an open quoted-string runs to the end"
                 (["a", "\"b, c"], Headers.splitList "a, \"b, c")
      val () = checkStringList "inner spaces are kept"
                 (["text/html; q=0.8", "*/*"], Headers.splitList "text/html; q=0.8, */*")
      val lh = Headers.fromList [("Accept", "a, b"), ("X", "1"), ("accept", "c"), ("Accept", "")]
      val () = checkStringList "getList joins every line" (["a", "b", "c"], Headers.getList lh "ACCEPT")
      val () = checkStringList "getList of a missing field" ([], Headers.getList lh "nope")
      val () = checkStringList "getList of a single value" (["1"], Headers.getList lh "x")
    in
      ()
    end

  val phrases =
    [ (100, "Continue"), (101, "Switching Protocols"), (102, "Processing"),
      (103, "Early Hints"), (200, "OK"), (201, "Created"), (202, "Accepted"),
      (203, "Non-Authoritative Information"), (204, "No Content"), (205, "Reset Content"),
      (206, "Partial Content"), (207, "Multi-Status"), (208, "Already Reported"),
      (226, "IM Used"), (300, "Multiple Choices"), (301, "Moved Permanently"),
      (302, "Found"), (303, "See Other"), (304, "Not Modified"), (305, "Use Proxy"),
      (307, "Temporary Redirect"), (308, "Permanent Redirect"), (400, "Bad Request"),
      (401, "Unauthorized"), (402, "Payment Required"), (403, "Forbidden"),
      (404, "Not Found"), (405, "Method Not Allowed"), (406, "Not Acceptable"),
      (407, "Proxy Authentication Required"), (408, "Request Timeout"), (409, "Conflict"),
      (410, "Gone"), (411, "Length Required"), (412, "Precondition Failed"),
      (413, "Content Too Large"), (414, "URI Too Long"), (415, "Unsupported Media Type"),
      (416, "Range Not Satisfiable"), (417, "Expectation Failed"), (418, "I'm a teapot"),
      (421, "Misdirected Request"), (422, "Unprocessable Content"), (423, "Locked"),
      (424, "Failed Dependency"), (425, "Too Early"), (426, "Upgrade Required"),
      (428, "Precondition Required"), (429, "Too Many Requests"),
      (431, "Request Header Fields Too Large"), (451, "Unavailable For Legal Reasons"),
      (500, "Internal Server Error"), (501, "Not Implemented"), (502, "Bad Gateway"),
      (503, "Service Unavailable"), (504, "Gateway Timeout"),
      (505, "HTTP Version Not Supported"), (506, "Variant Also Negotiates"),
      (507, "Insufficient Storage"), (508, "Loop Detected"), (510, "Not Extended"),
      (511, "Network Authentication Required") ]

  fun statusTests () =
    let
      val () = section "status: every reason phrase"
      val () = List.app (fn (c, p) => checkString (Int.toString c) (p, Status.reason c)) phrases
      val known = List.map #1 phrases
      val () = checkInt "number of known codes" (62, List.length known)
      val () = checkBool "isKnown agrees with the table for 0..999"
                 (true, allOf 1000 (fn c => Status.isKnown c = List.exists (fn k => k = c) known))
      val () = checkBool "every other code is Unknown"
                 (true, allOf 1000 (fn c => List.exists (fn k => k = c) known
                                            orelse Status.reason c = "Unknown"))
      val () = checkString "a negative code" ("Unknown", Status.reason ~1)
      val () = checkString "line of an unknown code" ("299 Unknown", Status.line 299)
      val () = checkString "line of a new code" ("451 Unavailable For Legal Reasons", Status.line 451)

      val () = section "status: classes"
      val () = checkIntList "classOf at the edges"
                 ([0, 1, 1, 2, 3, 4, 5, 5, 0, 0, 0],
                  List.map Status.classOf [99, 100, 199, 200, 300, 400, 500, 599, 600, 0, ~100])
      val () = checkBool "isInformational 100" (true, Status.isInformational 100)
      val () = checkBool "isInformational 103" (true, Status.isInformational 103)
      val () = checkBool "isInformational 200" (false, Status.isInformational 200)
      val () = checkBool "isInformational 99" (false, Status.isInformational 99)
      val () = checkBool "isSuccess 300" (false, Status.isSuccess 300)
      val () = checkBool "isRedirect 308" (true, Status.isRedirect 308)
      val () = checkBool "isClientError 499" (true, Status.isClientError 499)
      val () = checkBool "isServerError 599" (true, Status.isServerError 599)
      val () = checkBool "isServerError 600" (false, Status.isServerError 600)
      val () = checkBool "exactly one class predicate holds for 100..599"
                 (true, allOf 500 (fn i =>
                    let val c = i + 100
                        val n = List.length (List.filter (fn p => p c)
                                  [Status.isInformational, Status.isSuccess, Status.isRedirect,
                                   Status.isClientError, Status.isServerError])
                    in n = 1 end))

      val () = section "status: cacheable by default, allowsBody"
      val () = checkIntList "cacheable by default (RFC 9110 15.1)"
                 ([200, 203, 204, 206, 300, 301, 308, 404, 405, 410, 414, 501],
                  List.filter Status.isCacheableByDefault (List.tabulate (1000, fn i => i)))
      val () = checkIntList "known codes that never have content"
                 ([100, 101, 102, 103, 204, 304],
                  List.filter (fn c => not (Status.allowsBody c)) known)
      val () = checkBool "allowsBody 199" (false, Status.allowsBody 199)
      val () = checkBool "allowsBody 200" (true, Status.allowsBody 200)
      val () = checkBool "allowsBody 205" (true, Status.allowsBody 205)
      val () = checkBool "allowsBody of an out-of-range code" (true, Status.allowsBody 999)
    in
      ()
    end

  fun constructorTests () =
    let
      val () = section "constructors"
      val r = Http.response 404 (Headers.fromList [("X", "1")]) "gone"
      val () = checkString "response fills version and reason, keeps headers and body"
                 ("HTTP/1.1 404 Not Found [X=1] \"gone\"", showResp r)
      val () = checkString "response adds no Content-Length"
                 ("HTTP/1.1 200 OK\r\n\r\nbody",
                  Http.serializeResponse (Http.response 200 Headers.empty "body"))
      val () = checkString "response with an unregistered code"
                 ("HTTP/1.1 299 Unknown\r\n\r\n",
                  Http.serializeResponse (Http.response 299 Headers.empty ""))
      val () = checkString "response with a newly listed code"
                 ("HTTP/1.1 207 Multi-Status\r\n\r\n",
                  Http.serializeResponse (Http.response 207 Headers.empty ""))
      val () = checkString "put serialization"
                 ("PUT /item/1 HTTP/1.1\r\nContent-Length: 3\r\n\r\nabc",
                  Http.serializeRequest (Http.put "/item/1" "abc"))
      val () = checkString "put with an empty body"
                 ("PUT /x HTTP/1.1\r\nContent-Length: 0\r\n\r\n",
                  Http.serializeRequest (Http.put "/x" ""))
      val () = checkString "delete serialization"
                 ("DELETE /x HTTP/1.1\r\n\r\n", Http.serializeRequest (Http.delete "/x"))
      val () = checkString "text sets type and length"
                 ("HTTP/1.1 201 Created [Content-Type=text/plain; charset=utf-8,Content-Length=2] \"hi\"",
                  showResp (Http.text 201 "hi"))
      val () = checkString "redirectWith 308"
                 ("HTTP/1.1 308 Permanent Redirect\r\nLocation: /n\r\nContent-Length: 0\r\n\r\n",
                  Http.serializeResponse (Http.redirectWith 308 "/n"))
      val () = checkString "a serialized redirect reads back with an empty body"
                 ("HTTP/1.1 302 Found [Location=/new,Content-Length=0] \"\" + \"NEXT\"",
                  rdResp "GET" false (Http.serializeResponse (Http.redirect "/new") ^ "NEXT"))
      val () = checkBool "checkResponse accepts a built response" (true, Http.checkResponse r)
      val () = checkBool "checkResponse rejects status 99"
                 (false, Http.checkResponse (Http.response 99 Headers.empty ""))
      val () = checkBool "checkResponse rejects a bad header name"
                 (false, Http.checkResponse (Http.response 200 (Headers.fromList [("a b", "1")]) ""))
      val () = checkBool "serializeResponseChecked rejects LF in a value"
                 (true, Http.serializeResponseChecked
                          (Http.response 200 (Headers.fromList [("a", "1\nb: 2")]) "") = NONE)
      val () = checkBool "checkRequest rejects an empty method"
                 (false, Http.checkRequest { method = "", target = "/", version = "HTTP/1.1"
                                           , headers = Headers.empty, body = "" })
      val () = checkBool "checkRequest rejects a bad version"
                 (false, Http.checkRequest { method = "GET", target = "/", version = "HTTP/1"
                                           , headers = Headers.empty, body = "" })
    in
      ()
    end

  (* (name, message, result of readRequest with the default limits) *)
  val requestCorpus =
    [ ("minimal request", "GET / HTTP/1.1\r\nHost: x\r\n\r\n",
       "GET / HTTP/1.1 [Host=x] \"\" + \"\"")
    , ("bare LF line ends (RFC 9112 2.2)", "GET / HTTP/1.1\nHost: x\n\n",
       "GET / HTTP/1.1 [Host=x] \"\" + \"\"")
    , ("mixed line ends", "GET / HTTP/1.1\r\nHost: x\n\r\n",
       "GET / HTTP/1.1 [Host=x] \"\" + \"\"")
    , ("no headers, HTTP/1.0", "GET /a HTTP/1.0\r\n\r\n",
       "GET /a HTTP/1.0 [] \"\" + \"\"")
    , ("no space after the colon", "GET / HTTP/1.1\r\nHost:x\r\n\r\n",
       "GET / HTTP/1.1 [Host=x] \"\" + \"\"")
    , ("whitespace around the value is removed (5.1)", "GET / HTTP/1.1\r\nHost: \t x \t \r\n\r\n",
       "GET / HTTP/1.1 [Host=x] \"\" + \"\"")
    , ("empty field value", "GET / HTTP/1.1\r\nX:\r\nY: \r\n\r\n",
       "GET / HTTP/1.1 [X=,Y=] \"\" + \"\"")
    , ("colon inside the value", "GET / HTTP/1.1\r\nHost: h:8080\r\n\r\n",
       "GET / HTTP/1.1 [Host=h:8080] \"\" + \"\"")
    , ("obs-text in a value", "GET / HTTP/1.1\r\nX: \200\255\r\n\r\n",
       "GET / HTTP/1.1 [X=\\200\\255] \"\" + \"\"")
    , ("repeated fields keep their order", "GET / HTTP/1.1\r\nA: 1\r\nB: 2\r\na: 3\r\n\r\n",
       "GET / HTTP/1.1 [A=1,B=2,a=3] \"\" + \"\"")
    , ("asterisk-form", "OPTIONS * HTTP/1.1\r\nHost: x\r\n\r\n",
       "OPTIONS * HTTP/1.1 [Host=x] \"\" + \"\"")
    , ("authority-form", "CONNECT h:443 HTTP/1.1\r\nHost: h:443\r\n\r\n",
       "CONNECT h:443 HTTP/1.1 [Host=h:443] \"\" + \"\"")
    , ("absolute-form", "GET http://h/p?q HTTP/1.1\r\nHost: h\r\n\r\n",
       "GET http://h/p?q HTTP/1.1 [Host=h] \"\" + \"\"")
    , ("extension method", "M-SEARCH * HTTP/1.1\r\n\r\n",
       "M-SEARCH * HTTP/1.1 [] \"\" + \"\"")
    , ("a request without framing fields has no body (6.3 rule 6)",
       "GET / HTTP/1.1\r\nHost: x\r\n\r\nGET /2 HTTP/1.1\r\n\r\n",
       "GET / HTTP/1.1 [Host=x] \"\" + \"GET /2 HTTP/1.1\\r\\n\\r\\n\"")
    , ("Content-Length body and the bytes after it",
       "POST /p HTTP/1.1\r\nContent-Length: 5\r\n\r\nhelloGET",
       "POST /p HTTP/1.1 [Content-Length=5] \"hello\" + \"GET\"")
    , ("Content-Length: 0", "POST /p HTTP/1.1\r\nContent-Length: 0\r\n\r\nrest",
       "POST /p HTTP/1.1 [Content-Length=0] \"\" + \"rest\"")
    , ("Content-Length with leading zeros", "POST /p HTTP/1.1\r\nContent-Length: 002\r\n\r\nabc",
       "POST /p HTTP/1.1 [Content-Length=002] \"ab\" + \"c\"")
    , ("identical Content-Length lines (6.3 rule 5)",
       "POST /p HTTP/1.1\r\nContent-Length: 2\r\nContent-Length: 2\r\n\r\nabc",
       "POST /p HTTP/1.1 [Content-Length=2,Content-Length=2] \"ab\" + \"c\"")
    , ("identical Content-Length list members",
       "POST /p HTTP/1.1\r\nContent-Length: 2, 2\r\n\r\nabc",
       "POST /p HTTP/1.1 [Content-Length=2, 2] \"ab\" + \"c\"")
    , ("a body may contain CRLF CRLF",
       "POST /p HTTP/1.1\r\nContent-Length: 6\r\n\r\n\r\n\r\nab",
       "POST /p HTTP/1.1 [Content-Length=6] \"\\r\\n\\r\\nab\" + \"\"")
    , ("chunked body", "POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\nNEXT",
       "POST /c HTTP/1.1 [Transfer-Encoding=chunked] \"Wikipedia\" + \"NEXT\"")
    , ("chunked, name in upper case", "POST /c HTTP/1.1\r\nTransfer-Encoding: CHUNKED\r\n\r\n0\r\n\r\n",
       "POST /c HTTP/1.1 [Transfer-Encoding=CHUNKED] \"\" + \"\"")
    , ("chunked as the final coding of two",
       "POST /c HTTP/1.1\r\nTransfer-Encoding: gzip, chunked\r\n\r\n1\r\nz\r\n0\r\n\r\n",
       "POST /c HTTP/1.1 [Transfer-Encoding=gzip, chunked] \"z\" + \"\"")
    , ("chunked as the final coding over two lines",
       "POST /c HTTP/1.1\r\nTransfer-Encoding: gzip\r\nTransfer-Encoding: chunked\r\n\r\n1\r\nz\r\n0\r\n\r\n",
       "POST /c HTTP/1.1 [Transfer-Encoding=gzip,Transfer-Encoding=chunked] \"z\" + \"\"")
    , ("chunked with trailers, which readRequest drops",
       "POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\nX-T: 1\r\n\r\nN",
       "POST /c HTTP/1.1 [Transfer-Encoding=chunked] \"abc\" + \"N\"")
    , ("chunked with bare LF everywhere: chunked framing needs CRLF (7.1)",
       "POST /c HTTP/1.1\nTransfer-Encoding: chunked\n\n3\nabc\n0\n\n",
       "BadChunk")
    , ("bare LF in the head, CRLF in the chunked body",
       "POST /c HTTP/1.1\nTransfer-Encoding: chunked\n\n3\r\nabc\r\n0\r\n\r\n",
       "POST /c HTTP/1.1 [Transfer-Encoding=chunked] \"abc\" + \"\"")
      (* request smuggling shapes: the point is that exactly one reading exists *)
    , ("CL.TE: Transfer-Encoding wins (6.3 rule 3)",
       "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\nG",
       "POST / HTTP/1.1 [Host=x,Content-Length=6,Transfer-Encoding=chunked] \"\" + \"G\"")
    , ("TE.CL: Transfer-Encoding wins (6.3 rule 3)",
       "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 3\r\nTransfer-Encoding: chunked\r\n\r\n8\r\nSMUGGLED\r\n0\r\n\r\n",
       "POST / HTTP/1.1 [Host=x,Content-Length=3,Transfer-Encoding=chunked] \"SMUGGLED\" + \"\"")
    , ("obfuscated TE: tab after the colon is still chunked",
       "POST / HTTP/1.1\r\nTransfer-Encoding:\tchunked\r\n\r\n0\r\n\r\n",
       "POST / HTTP/1.1 [Transfer-Encoding=chunked] \"\" + \"\"")
    , ("obfuscated TE: xchunked", "POST / HTTP/1.1\r\nTransfer-Encoding: xchunked\r\n\r\n0\r\n\r\n",
       "BadFraming")
    , ("obfuscated TE: quoted", "POST / HTTP/1.1\r\nTransfer-Encoding: \"chunked\"\r\n\r\n0\r\n\r\n",
       "BadFraming")
    , ("obfuscated TE: chunked then another line",
       "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: x\r\n\r\n0\r\n\r\n",
       "BadFraming")
    , ("obfuscated TE: space before the colon",
       "POST / HTTP/1.1\r\nTransfer-Encoding : chunked\r\n\r\n0\r\n\r\n",
       "BadHeaderName(Transfer-Encoding )")
    , ("obfuscated TE: folded line",
       "POST / HTTP/1.1\r\nX: y\r\n Transfer-Encoding: chunked\r\n\r\n0\r\n\r\n",
       "BadHeaderName( Transfer-Encoding)")
    , ("obfuscated TE: name with a trailing tab",
       "POST / HTTP/1.1\r\nTransfer-Encoding\t: chunked\r\n\r\n0\r\n\r\n",
       "BadHeaderName(Transfer-Encoding\\t)")
    , ("chunked not final", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked, gzip\r\n\r\n",
       "BadFraming")
    , ("chunked twice", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked, chunked\r\n\r\n0\r\n\r\n",
       "BadFraming")
    , ("a request with a non-chunked final coding (6.3 rule 4)",
       "POST / HTTP/1.1\r\nTransfer-Encoding: gzip\r\n\r\nabc", "BadFraming")
    , ("an empty Transfer-Encoding on a request",
       "POST / HTTP/1.1\r\nTransfer-Encoding:\r\n\r\nabc", "BadFraming")
    , ("differing Content-Length lines",
       "POST / HTTP/1.1\r\nContent-Length: 5\r\nContent-Length: 2\r\n\r\nhello", "BadFraming")
    , ("differing Content-Length members", "POST / HTTP/1.1\r\nContent-Length: 5, 2\r\n\r\nhello",
       "BadFraming")
    , ("negative Content-Length", "POST / HTTP/1.1\r\nContent-Length: -1\r\n\r\nhi", "BadFraming")
    , ("signed Content-Length", "POST / HTTP/1.1\r\nContent-Length: +2\r\n\r\nhi", "BadFraming")
    , ("Content-Length with a suffix", "POST / HTTP/1.1\r\nContent-Length: 2abc\r\n\r\nhi", "BadFraming")
    , ("hex Content-Length", "POST / HTTP/1.1\r\nContent-Length: 0x2\r\n\r\nhi", "BadFraming")
    , ("empty Content-Length", "POST / HTTP/1.1\r\nContent-Length:\r\n\r\nhi", "BadFraming")
    , ("Content-Length with an empty member", "POST / HTTP/1.1\r\nContent-Length: 2,\r\n\r\nhi", "BadFraming")
    , ("Content-Length above 2^31-1", "POST / HTTP/1.1\r\nContent-Length: 2147483648\r\n\r\nhi", "BadFraming")
    , ("Content-Length far above any Int", "POST / HTTP/1.1\r\nContent-Length: 99999999999999999999999\r\n\r\nhi",
       "BadFraming")
      (* start line *)
    , ("empty input", "", "Incomplete")
    , ("an empty line first", "\r\nGET / HTTP/1.1\r\n\r\n", "BadStartLine")
    , ("one word", "GET\r\n\r\n", "BadStartLine")
    , ("no version", "GET /\r\n\r\n", "BadVersion")
    , ("two spaces after the method", "GET  / HTTP/1.1\r\n\r\n", "BadStartLine")
    , ("two spaces before the version", "GET /  HTTP/1.1\r\n\r\n", "BadVersion")
    , ("a fourth word", "GET / HTTP/1.1 x\r\n\r\n", "BadVersion")
    , ("space in the target", "GET /a b HTTP/1.1\r\n\r\n", "BadVersion")
    , ("tab as separator", "GET\t/\tHTTP/1.1\r\n\r\n", "BadStartLine")
    , ("method is not a token", "G@T / HTTP/1.1\r\n\r\n", "BadStartLine")
    , ("control character in the target", "GET /\001 HTTP/1.1\r\n\r\n", "BadStartLine")
    , ("leading space", " GET / HTTP/1.1\r\n\r\n", "BadStartLine")
    , ("lower-case version", "GET / http/1.1\r\n\r\n", "BadVersion")
    , ("two-digit minor version", "GET / HTTP/1.10\r\n\r\n", "BadVersion")
    , ("version without a minor part", "GET / HTTP/2\r\n\r\n", "BadVersion")
    , ("version with a letter", "GET / HTTP/1.x\r\n\r\n", "BadVersion")
    , ("bare CR inside the request line", "GET / HTTP/1.1\rX\r\n\r\n", "BadVersion")
      (* header lines *)
    , ("space before the colon (5.1)", "GET / HTTP/1.1\r\nHost : x\r\n\r\n", "BadHeaderName(Host )")
    , ("empty field name", "GET / HTTP/1.1\r\n: x\r\n\r\n", "BadHeaderName()")
    , ("folded line (5.2)", "GET / HTTP/1.1\r\nA: 1\r\n b: c\r\n\r\n", "BadHeaderName( b)")
    , ("folded line without a colon", "GET / HTTP/1.1\r\nA: 1\r\n\tmore\r\n\r\n", "BadHeaderName(\\tmore)")
    , ("line without a colon", "GET / HTTP/1.1\r\nNoColon\r\n\r\n", "BadHeaderName(NoColon)")
    , ("name with a separator", "GET / HTTP/1.1\r\nA(b): 1\r\n\r\n", "BadHeaderName(A(b))")
    , ("bare CR in a value", "GET / HTTP/1.1\r\nX: a\rb\r\n\r\n", "BadHeaderValue(X)")
    , ("NUL in a value", "GET / HTTP/1.1\r\nX: a\000b\r\n\r\n", "BadHeaderValue(X)")
    , ("CR CR LF line end", "GET / HTTP/1.1\r\nX: a\r\r\n\r\n", "BadHeaderValue(X)")
    , ("the first bad line is reported", "GET / HTTP/1.1\r\nX: a\000\r\nB d\r\n\r\n", "BadHeaderValue(X)")
    , ("a bad line is reported before the head is complete", "GET / HTTP/1.1\r\nB d\r\nHost: x", "BadHeaderName(B d)")
    , ("a bad start line is reported before the head is complete", "GET /\r\nHost", "BadVersion")
      (* incomplete *)
    , ("no line end", "GET / HTTP/1.1", "Incomplete")
    , ("no empty line", "GET / HTTP/1.1\r\nHost: x\r\n", "Incomplete")
    , ("head ends in a lone CR", "GET / HTTP/1.1\r\nHost: x\r\n\r", "Incomplete")
    , ("short Content-Length body", "POST / HTTP/1.1\r\nContent-Length: 5\r\n\r\nhell", "Incomplete")
    , ("chunked body without its last chunk", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n", "Incomplete")
    , ("chunked body without the final empty line", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n", "Incomplete")
      (* chunked coding *)
    , ("chunk size is not hex", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n", "BadChunk")
    , ("empty chunk-size line", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n\r\n", "BadChunk")
    , ("chunk data longer than its size", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWikiX\r\n0\r\n\r\n", "BadChunk")
    , ("no CRLF after chunk data", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki5\r\npedia\r\n0\r\n\r\n", "BadChunk")
    , ("CR without LF after chunk data", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n1\r\na\rX", "BadChunk")
    , ("bad trailer line", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nBad Trailer\r\n\r\n", "BadHeaderName(Bad Trailer)")
    ]

  (* (name, request method, eof, message, result of readResponse) *)
  val responseCorpus =
    [ ("Content-Length response", "GET", false, "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nhiHTTP",
       "HTTP/1.1 200 OK [Content-Length=2] \"hi\" + \"HTTP\"")
    , ("chunked response", "GET", false, "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nhi\r\n0\r\n\r\n",
       "HTTP/1.1 200 OK [Transfer-Encoding=chunked] \"hi\" + \"\"")
    , ("empty reason phrase", "GET", false, "HTTP/1.1 204 \r\n\r\n", "HTTP/1.1 204  [] \"\" + \"\"")
    , ("no reason phrase and no space", "GET", false, "HTTP/1.1 204\r\n\r\n", "HTTP/1.1 204  [] \"\" + \"\"")
    , ("reason phrase with spaces", "GET", false, "HTTP/1.1 404 Not  Found here\r\nContent-Length: 0\r\n\r\n",
       "HTTP/1.1 404 Not  Found here [Content-Length=0] \"\" + \"\"")
    , ("HTTP/1.0 response", "GET", true, "HTTP/1.0 200 OK\r\n\r\nabc", "HTTP/1.0 200 OK [] \"abc\" + \"\"")
    , ("body until close, connection closed (6.3 rule 8)", "GET", true, "HTTP/1.1 200 OK\r\n\r\nall of it",
       "HTTP/1.1 200 OK [] \"all of it\" + \"\"")
    , ("body until close, empty", "GET", true, "HTTP/1.1 200 OK\r\n\r\n", "HTTP/1.1 200 OK [] \"\" + \"\"")
    , ("body until close, connection still open", "GET", false, "HTTP/1.1 200 OK\r\n\r\nall of it", "Incomplete")
    , ("response to HEAD has no body (6.3 rule 1)", "HEAD", false, "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nHTTP/1.1",
       "HTTP/1.1 200 OK [Content-Length=10] \"\" + \"HTTP/1.1\"")
    , ("response to HEAD with chunked", "HEAD", false, "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n",
       "HTTP/1.1 200 OK [Transfer-Encoding=chunked] \"\" + \"\"")
    , ("204 has no body", "GET", false, "HTTP/1.1 204 No Content\r\n\r\nNEXT", "HTTP/1.1 204 No Content [] \"\" + \"NEXT\"")
    , ("304 has no body despite Content-Length", "GET", false, "HTTP/1.1 304 Not Modified\r\nContent-Length: 5\r\n\r\nNEXT",
       "HTTP/1.1 304 Not Modified [Content-Length=5] \"\" + \"NEXT\"")
    , ("100 has no body", "POST", false, "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\n\r\n",
       "HTTP/1.1 100 Continue [] \"\" + \"HTTP/1.1 200 OK\\r\\n\\r\\n\"")
    , ("2xx to CONNECT has no body (6.3 rule 2)", "CONNECT", false, "HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\ntunnel",
       "HTTP/1.1 200 OK [Content-Length=3] \"\" + \"tunnel\"")
    , ("4xx to CONNECT has a body", "CONNECT", false, "HTTP/1.1 403 Forbidden\r\nContent-Length: 2\r\n\r\nnoXY",
       "HTTP/1.1 403 Forbidden [Content-Length=2] \"no\" + \"XY\"")
    , ("a response with a non-chunked final coding runs to close (6.3 rule 4)", "GET", true,
       "HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip\r\n\r\nzzz", "HTTP/1.1 200 OK [Transfer-Encoding=gzip] \"zzz\" + \"\"")
    , ("chunked not final in a response", "GET", true, "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked, gzip\r\n\r\nzzz", "BadFraming")
    , ("differing Content-Length in a response", "GET", true, "HTTP/1.1 200 OK\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\nzzz", "BadFraming")
    , ("short body at close", "GET", true, "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nzzz", "Incomplete")
    , ("two-digit status", "GET", false, "HTTP/1.1 20 OK\r\n\r\n", "BadStatus")
    , ("four-digit status", "GET", false, "HTTP/1.1 2000 OK\r\n\r\n", "BadStatus")
    , ("signed status", "GET", false, "HTTP/1.1 -200 OK\r\n\r\n", "BadStatus")
    , ("status with a letter", "GET", false, "HTTP/1.1 2x0 OK\r\n\r\n", "BadStatus")
    , ("no status", "GET", false, "HTTP/1.1\r\n\r\n", "BadStartLine")
    , ("two spaces before the status", "GET", false, "HTTP/1.1  200 OK\r\n\r\n", "BadStatus")
    , ("bad version in a response", "GET", false, "HTTP/1 200 OK\r\n\r\n", "BadVersion")
    , ("a request where a response is expected", "GET", false, "GET / HTTP/1.1\r\n\r\n", "BadVersion")
    , ("NUL in the reason phrase", "GET", false, "HTTP/1.1 200 O\000K\r\n\r\n", "BadStartLine")
    , ("bad header in a response", "GET", false, "HTTP/1.1 200 OK\r\nA b: c\r\n\r\n", "BadHeaderName(A b)")
    , ("truncated status line", "GET", true, "HTTP/1.1 200 OK", "Incomplete")
    ]

  fun corpusTests () =
    let
      val () = section "conformance: requests (readRequest)"
      val () = List.app (fn (name, msg, expected) => checkString name (expected, rd msg)) requestCorpus

      val () = section "conformance: responses (readResponse)"
      val () = List.app (fn (name, m, eof, msg, expected) =>
                           checkString name (expected, rdResp m eof msg)) responseCorpus

      val () = section "conformance: old and new parsers agree"
      val reqMsgs = List.map #2 requestCorpus @ List.map #4 responseCorpus
      val () = checkBool "parseRequestE is Ok exactly when parseRequest is SOME"
                 (true, List.all (fn m => resIsOk (Http.parseRequestE m) = optIsSome (Http.parseRequest m)) reqMsgs)
      val () = checkBool "parseResponseE is Ok exactly when parseResponse is SOME"
                 (true, List.all (fn m => resIsOk (Http.parseResponseE m) = optIsSome (Http.parseResponse m)) reqMsgs)
      val () = checkBool "parseRequestE returns the record of parseRequest"
                 (true, List.all (fn m => case (Http.parseRequestE m, Http.parseRequest m) of
                                              (Http.Ok a, SOME b) => showReq a = showReq b
                                            | (Http.Err _, NONE) => true
                                            | _ => false) reqMsgs)
      val () = checkBool "parseResponseE returns the record of parseResponse"
                 (true, List.all (fn m => case (Http.parseResponseE m, Http.parseResponse m) of
                                              (Http.Ok a, SOME b) => showResp a = showResp b
                                            | (Http.Err _, NONE) => true
                                            | _ => false) reqMsgs)
      (* the same over every prefix of every corpus message *)
      fun prefixes m = List.tabulate (String.size m + 1, fn k => String.substring (m, 0, k))
      val () = checkBool "the request parsers agree on every prefix of every message"
                 (true, List.all (fn m => List.all (fn p =>
                    resIsOk (Http.parseRequestE p) = optIsSome (Http.parseRequest p)) (prefixes m)) reqMsgs)
      val () = checkBool "the response parsers agree on every prefix of every message"
                 (true, List.all (fn m => List.all (fn p =>
                    resIsOk (Http.parseResponseE p) = optIsSome (Http.parseResponse p)) (prefixes m)) reqMsgs)
      (* decodeBody and decodeBodyE on the head and remainder of each message *)
      fun bodyAgrees m =
        case Http.parseRequest m of
            NONE => true
          | SOME r =>
              (case (Http.decodeBodyE (#headers r) (#body r), Http.decodeBody (#headers r) (#body r)) of
                   (Http.Ok a, SOME b) => a = b
                 | (Http.Err _, NONE) => true
                 | _ => false)
      (* They differ only where decodeChunkedFull is stricter than
         decodeChunked (chunk extensions, bare LF in chunked framing); the
         corpus has one such message. *)
      val () = checkStringList "decodeBodyE agrees with decodeBody on the corpus, but for"
                 (["chunked with bare LF everywhere: chunked framing needs CRLF (7.1)"],
                  List.mapPartial (fn (name, m, _) => if bodyAgrees m then NONE else SOME name) requestCorpus)
      val () = checkBool "decodeBodyE agrees with decodeBody on the response corpus"
                 (true, List.all bodyAgrees (List.map #4 responseCorpus))
      val () = checkString "parseRequestE keeps everything after the head as the body"
                 ("POST /p HTTP/1.1 [Content-Length=5] \"helloGET\"",
                  case Http.parseRequestE "POST /p HTTP/1.1\r\nContent-Length: 5\r\n\r\nhelloGET" of
                      Http.Ok r => showReq r | Http.Err e => showErr e)
      val () = checkString "parseResponseE reports the reason"
                 ("BadStatus", case Http.parseResponseE "HTTP/1.1 2000 OK\r\n\r\n" of
                                   Http.Ok r => showResp r | Http.Err e => showErr e)

      val () = section "conformance: truncation"
      val okReqs = List.filter (fn (_, m, e) => resIsOk (Http.readRequest dl m)) requestCorpus
      val () = checkInt "valid requests in the corpus" (30, List.length okReqs)
      (* the whole message without the bytes that follow it *)
      fun exact m =
        case Http.readRequest dl m of
            Http.Ok (_, rest) => String.substring (m, 0, String.size m - String.size rest)
          | Http.Err _ => m
      fun truncOk m =
        let val m = exact m
        in allOf (String.size m)
                 (fn k => rd (String.substring (m, 0, k)) = "Incomplete")
        end
      val () = checkBool "every proper prefix of a valid request is Incomplete"
                 (true, List.all (fn (_, m, _) => truncOk m) okReqs)
      val () = checkBool "a valid request is read the same with any bytes after it"
                 (true, List.all (fn (_, m, _) =>
                    let val m = exact m
                    in case (Http.readRequest dl m, Http.readRequest dl (m ^ "\r\nGET x")) of
                           (Http.Ok (a, ""), Http.Ok (b, "\r\nGET x")) => showReq a = showReq b
                         | _ => false
                    end) okReqs)
      fun exactResp (m, eof, msg) =
        case Http.readResponse dl {requestMethod = m, eof = eof} msg of
            Http.Ok (_, rest) => String.substring (msg, 0, String.size msg - String.size rest)
          | Http.Err _ => msg
      val okResps = List.filter (fn (_, m, eof, msg, _) =>
                       not eof andalso resIsOk (Http.readResponse dl {requestMethod = m, eof = eof} msg))
                       responseCorpus
      val () = checkInt "valid length-delimited responses in the corpus" (12, List.length okResps)
      val () = checkBool "every proper prefix of a valid response is Incomplete"
                 (true, List.all (fn (_, m, eof, msg, _) =>
                    let val msg = exactResp (m, eof, msg)
                    in allOf (String.size msg)
                         (fn k => rdResp m false (String.substring (msg, 0, k)) = "Incomplete")
                    end) okResps)
      val () = checkBool "a prefix of a valid head is Incomplete for parseRequestE"
                 (true, let val m = "GET /a?b HTTP/1.1\r\nHost: x\r\nAccept: */*\r\n\r\n"
                        in allOf (String.size m) (fn k =>
                             case Http.parseRequestE (String.substring (m, 0, k)) of
                                 Http.Err Http.Incomplete => true | _ => false)
                        end)

      val () = section "conformance: no input raises"
      (* every corpus message with one byte replaced by a troublesome one *)
      val troublesome = [#"\000", #"\r", #"\n", #" ", #":", #",", #";", #"\"", #"-", #"9", #"f", #"\255", #"\011", #"\012", #"\t"]
      fun mutate m k c = String.substring (m, 0, k) ^ String.str c ^ String.extract (m, k + 1, NONE)
      fun survives m =
        allOf (String.size m) (fn k =>
          List.all (fn c =>
            let val x = mutate m k c
                val _ = Http.readRequest dl x
                val _ = Http.readResponse dl {requestMethod = "GET", eof = true} x
                val a = resIsOk (Http.parseRequestE x) = optIsSome (Http.parseRequest x)
                val b = resIsOk (Http.parseResponseE x) = optIsSome (Http.parseResponse x)
            in a andalso b end) troublesome)
      val () = checkBool "single-byte mutations of the request corpus"
                 (true, (List.all (fn (_, m, _) => survives m) requestCorpus) handle _ => false)
      val () = checkBool "single-byte mutations of the response corpus"
                 (true, (List.all (fn (_, _, _, m, _) => survives m) responseCorpus) handle _ => false)
    in
      ()
    end

  fun framingTests () =
    let
      fun req hs : Http.request =
        { method = "POST", target = "/", version = "HTTP/1.1"
        , headers = Headers.fromList hs, body = "" }
      fun resp code hs : Http.response = Http.response code (Headers.fromList hs) ""
      fun rf hs = showFraming (Http.requestFraming (req hs))
      fun sf m code hs = showFraming (Http.responseFraming {requestMethod = m} (resp code hs))

      val () = section "framing: requests (RFC 9112 6.3)"
      val () = checkString "no framing fields" ("NoBody", rf [])
      val () = checkString "Content-Length" ("Length 5", rf [("Content-Length", "5")])
      val () = checkString "Content-Length 0" ("Length 0", rf [("content-length", "0")])
      val () = checkString "largest Content-Length" ("Length 2147483647", rf [("Content-Length", "2147483647")])
      val () = checkString "Content-Length too large" ("Invalid", rf [("Content-Length", "2147483648")])
      val () = checkString "Content-Length twice, equal" ("Length 5", rf [("Content-Length", "5"), ("Content-Length", "5")])
      val () = checkString "Content-Length twice, differing" ("Invalid", rf [("Content-Length", "5"), ("Content-Length", "6")])
      val () = checkString "Content-Length list, equal" ("Length 5", rf [("Content-Length", "5, 5")])
      val () = checkString "Content-Length not a number" ("Invalid", rf [("Content-Length", "five")])
      val () = checkString "chunked" ("Chunked", rf [("Transfer-Encoding", "chunked")])
      val () = checkString "gzip then chunked" ("Chunked", rf [("Transfer-Encoding", "gzip, chunked")])
      val () = checkString "chunked then gzip" ("Invalid", rf [("Transfer-Encoding", "chunked, gzip")])
      val () = checkString "gzip only" ("Invalid", rf [("Transfer-Encoding", "gzip")])
      val () = checkString "chunked twice" ("Invalid", rf [("Transfer-Encoding", "chunked"), ("Transfer-Encoding", "chunked")])
      val () = checkString "Transfer-Encoding overrides Content-Length"
                 ("Chunked", rf [("Content-Length", "5"), ("Transfer-Encoding", "chunked")])
      val () = checkString "Transfer-Encoding overrides a bad Content-Length"
                 ("Chunked", rf [("Content-Length", "x"), ("Transfer-Encoding", "chunked")])
      val () = checkBool "hasBothFramingFields"
                 (true, Http.hasBothFramingFields (Headers.fromList [("content-length", "5"), ("TRANSFER-ENCODING", "chunked")]))
      val () = checkBool "hasBothFramingFields with one" (false, Http.hasBothFramingFields (Headers.fromList [("Content-Length", "5")]))
      val () = checkBool "hasBothFramingFields with none" (false, Http.hasBothFramingFields Headers.empty)

      val () = section "framing: responses (RFC 9112 6.3)"
      val () = checkString "no framing fields" ("UntilClose", sf "GET" 200 [])
      val () = checkString "Content-Length" ("Length 7", sf "GET" 200 [("Content-Length", "7")])
      val () = checkString "chunked" ("Chunked", sf "GET" 200 [("Transfer-Encoding", "chunked")])
      val () = checkString "gzip only runs to close" ("UntilClose", sf "GET" 200 [("Transfer-Encoding", "gzip")])
      val () = checkString "chunked then gzip" ("Invalid", sf "GET" 200 [("Transfer-Encoding", "chunked, gzip")])
      val () = checkString "bad Content-Length" ("Invalid", sf "GET" 200 [("Content-Length", "1, 2")])
      val () = checkString "HEAD" ("NoBody", sf "HEAD" 200 [("Content-Length", "7")])
      val () = checkString "HEAD with bad fields" ("NoBody", sf "HEAD" 200 [("Content-Length", "x")])
      val () = checkString "method names are case-sensitive" ("Length 7", sf "head" 200 [("Content-Length", "7")])
      val () = checkString "100" ("NoBody", sf "GET" 100 [("Content-Length", "7")])
      val () = checkString "101" ("NoBody", sf "GET" 101 [])
      val () = checkString "199" ("NoBody", sf "GET" 199 [("Transfer-Encoding", "chunked")])
      val () = checkString "204" ("NoBody", sf "GET" 204 [("Content-Length", "7")])
      val () = checkString "304" ("NoBody", sf "GET" 304 [("Content-Length", "7")])
      val () = checkString "205 follows its fields" ("Length 0", sf "GET" 205 [("Content-Length", "0")])
      val () = checkString "CONNECT 200" ("NoBody", sf "CONNECT" 200 [("Content-Length", "7")])
      val () = checkString "CONNECT 299" ("NoBody", sf "CONNECT" 299 [])
      val () = checkString "CONNECT 407" ("Length 7", sf "CONNECT" 407 [("Content-Length", "7")])
      val () = checkString "CONNECT 300" ("UntilClose", sf "CONNECT" 300 [])

      val () = section "decodeBodyE"
      fun db hs raw = showStrRes (Http.decodeBodyE (Headers.fromList hs) raw)
      val () = checkString "no fields: everything" ("\"abc\"", db [] "abc")
      val () = checkString "Content-Length takes a prefix" ("\"ab\"", db [("Content-Length", "2")] "abc")
      val () = checkString "short body" ("Incomplete", db [("Content-Length", "4")] "abc")
      val () = checkString "negative length" ("BadFraming", db [("Content-Length", "-1")] "abc")
      val () = checkString "differing lengths" ("BadFraming", db [("Content-Length", "1"), ("Content-Length", "2")] "abc")
      val () = checkString "chunked" ("\"Wiki\"", db [("Transfer-Encoding", "chunked")] "4\r\nWiki\r\n0\r\n\r\n")
      val () = checkString "chunked, cut short" ("Incomplete", db [("Transfer-Encoding", "chunked")] "4\r\nWi")
      val () = checkString "chunked, malformed" ("BadChunk", db [("Transfer-Encoding", "chunked")] "4\r\nWikiZ")
      val () = checkString "xchunked" ("BadFraming", db [("Transfer-Encoding", "xchunked")] "0\r\n\r\n")
      val () = checkString "gzip only: everything" ("\"zz\"", db [("Transfer-Encoding", "gzip")] "zz")
      val () = checkString "errorToString" ("bad header name: Host ", Http.errorToString (Http.BadHeaderName "Host "))
      val () = checkStringList "errorToString for every error"
                 (["incomplete message", "bad start line", "bad HTTP version", "bad status code",
                   "bad value for header: X", "bad message framing", "bad chunked coding",
                   "message too large"],
                  List.map Http.errorToString
                    [Http.Incomplete, Http.BadStartLine, Http.BadVersion, Http.BadStatus,
                     Http.BadHeaderValue "X", Http.BadFraming, Http.BadChunk, Http.TooLarge])
    in
      ()
    end

  fun chunkedTests () =
    let
      fun full s = showFull (Http.decodeChunkedFullE s)
      val () = section "chunked: decodeChunkedFull (RFC 9112 7.1)"
      val () = checkString "Wikipedia in chunks"
                 ("\"Wikipedia in \\r\\nchunks.\" [] + \"\"",
                  full "4\r\nWiki\r\n7\r\npedia i\r\nB\r\nn \r\nchunks.\r\n0\r\n\r\n")
      val () = checkString "empty body" ("\"\" [] + \"\"", full "0\r\n\r\n")
      val () = checkString "trailers and rest"
                 ("\"abc\" [Expires=never,X-Sum=6] + \"GET /\"",
                  full "3\r\nabc\r\n0\r\nExpires: never\r\nX-Sum:6\r\n\r\nGET /")
      val () = checkString "several zeros are still the last chunk" ("\"\" [] + \"\"", full "000\r\n\r\n")
      val () = checkString "leading zeros in a size" ("\"ab\" [] + \"\"", full "0002\r\nab\r\n0\r\n\r\n")
      val () = checkString "upper-case hex" ("\"0123456789\" [] + \"\"", full "A\r\n0123456789\r\n0\r\n\r\n")
      val () = checkString "chunk data may hold CRLF" ("\"\\r\\n\\r\\n\" [] + \"\"", full "4\r\n\r\n\r\n\r\n0\r\n\r\n")
      val () = checkString "bare LF is not a line end here" ("BadChunk", full "2\nab\n0\nT: 1\n\nx")
      val () = checkString "the same with CRLF" ("\"ab\" [T=1] + \"x\"", full "2\r\nab\r\n0\r\nT: 1\r\n\r\nx")
      val () = checkString "extension name" ("\"ab\" [] + \"\"", full "2;x\r\nab\r\n0\r\n\r\n")
      val () = checkString "extension name=token" ("\"ab\" [] + \"\"", full "2;x=1;y=z\r\nab\r\n0;last\r\n\r\n")
      val () = checkString "extension with a quoted value"
                 ("\"ab\" [] + \"\"", full "2;x=\"a b; \\\" c\"\r\nab\r\n0\r\n\r\n")
      val () = checkString "whitespace around ; and = (BWS)"
                 ("\"ab\" [] + \"\"", full "2 ; x = 1 ;\ty\r\nab\r\n0\r\n\r\n")
      val () = checkString "space inside an extension name" ("BadChunk", full "2;a b\r\nab\r\n0\r\n\r\n")
      val () = checkString "empty extension name" ("BadChunk", full "2;\r\nab\r\n0\r\n\r\n")
      val () = checkString "extension without a value" ("BadChunk", full "2;a=\r\nab\r\n0\r\n\r\n")
      val () = checkString "open quoted value" ("BadChunk", full "2;a=\"b\r\nab\r\n0\r\n\r\n")
      val () = checkString "text after a quoted value" ("BadChunk", full "2;a=\"b\"c\r\nab\r\n0\r\n\r\n")
      val () = checkString "trailing space after the size" ("BadChunk", full "2 \r\nab\r\n0\r\n\r\n")
      val () = checkString "leading space before the size" ("BadChunk", full " 2\r\nab\r\n0\r\n\r\n")
      val () = checkString "0x prefix" ("BadChunk", full "0x2\r\nab\r\n0\r\n\r\n")
      val () = checkString "signed size" ("BadChunk", full "-2\r\nab\r\n0\r\n\r\n")
      val () = checkString "empty input" ("Incomplete", full "")
      val () = checkString "size line without its end" ("Incomplete", full "4")
      val () = checkString "data cut short" ("Incomplete", full "4\r\nWi")
      val () = checkString "data without its CRLF" ("Incomplete", full "4\r\nWiki")
      val () = checkString "CR of the chunk end only" ("Incomplete", full "4\r\nWiki\r")
      val () = checkString "last chunk without the empty line" ("Incomplete", full "0\r\n")
      val () = checkString "trailer without the empty line" ("Incomplete", full "0\r\nA: b\r\n")
      val () = checkString "bad trailer value" ("BadHeaderValue(A)", full "0\r\nA: b\000\r\n\r\n")
      val () = checkString "chunk size 2^31-1 is accepted and then awaited" ("Incomplete", full "7fffffff\r\nabc")
      val () = checkString "chunk size 2^31" ("BadChunk", full "80000000\r\nabc")
      val () = checkString "chunk size 2^63" ("BadChunk", full "8000000000000000\r\nabc")
      val () = checkString "chunk size 2^64" ("BadChunk", full "10000000000000000\r\nabc")
      val () = checkString "chunk size 2^31 behind leading zeros" ("BadChunk", full "000000080000000\r\nabc")
      val () = checkBool "decodeChunked at 2^31-1, 2^31, 2^63"
                 (true, List.all (fn s => Http.decodeChunked (s ^ "\r\nabc") = NONE)
                                 ["7fffffff", "80000000", "8000000000000000"])
      val () = checkBool "parseChunkSize at 2^31-1" (true, Http.parseChunkSize "7FFFFFFF" = SOME 2147483647)
      val () = checkBool "parseChunkSize at 2^31" (true, Http.parseChunkSize "80000000" = NONE)
      val () = checkBool "decodeChunkedFull gives SOME"
                 (true, case Http.decodeChunkedFull "1\r\na\r\n0\r\nT: v\r\n\r\nrest" of
                            SOME {body = "a", trailers, rest = "rest"} => showHeaders trailers = "T=v"
                          | _ => false)
      val () = checkBool "decodeChunkedFull gives NONE" (true, not (optIsSome (Http.decodeChunkedFull "1\r\nab\r\n0\r\n\r\n")))
      (* where the old and new decoders differ, as documented *)
      val () = checkBool "decodeChunked ignores the extension text" (true, Http.decodeChunked "2;a b\r\nab\r\n0\r\n\r\n" = SOME "ab")
      val () = checkBool "decodeChunked rejects space before ;" (true, Http.decodeChunked "2 ;a\r\nab\r\n0\r\n\r\n" = NONE)

      val () = section "chunked: encoding"
      val () = checkString "encodeChunkedBy 4" ("4\r\nWiki\r\n4\r\npedi\r\n1\r\na\r\n0\r\n\r\n", Http.encodeChunkedBy 4 "Wikipedia")
      val () = checkString "encodeChunkedBy with an exact multiple" ("3\r\nabc\r\n3\r\ndef\r\n0\r\n\r\n", Http.encodeChunkedBy 3 "abcdef")
      val () = checkString "encodeChunkedBy larger than the body" ("3\r\nabc\r\n0\r\n\r\n", Http.encodeChunkedBy 100 "abc")
      val () = checkString "encodeChunkedBy of an empty body" ("0\r\n\r\n", Http.encodeChunkedBy 5 "")
      val () = checkString "sizes are written in hex"
                 ("1a\r\nabcdefghijklmnopqrstuvwxyz\r\n0\r\n\r\n", Http.encodeChunkedBy 26 "abcdefghijklmnopqrstuvwxyz")
      val () = checkBool "n < 1 is encodeChunked"
                 (true, List.all (fn b => Http.encodeChunkedBy 0 b = Http.encodeChunked b
                                          andalso Http.encodeChunkedBy ~3 b = Http.encodeChunked b)
                                 ["", "a", "Hello, world", "x\r\ny"])
      val tr = Headers.fromList [("X-Sum", "6"), ("Expires", "never")]
      val () = checkString "encodeChunkedWithTrailers"
                 ("2\r\nab\r\n1\r\nc\r\n0\r\nX-Sum: 6\r\nExpires: never\r\n\r\n", Http.encodeChunkedWithTrailers 2 "abc" tr)
      val () = checkString "encodeChunkedWithTrailers reads back"
                 ("\"abc\" [X-Sum=6,Expires=never] + \"\"", full (Http.encodeChunkedWithTrailers 2 "abc" tr))
      val body = "The quick brown fox\r\njumps over\000the lazy dog; 0\r\n\r\n"
      val () = checkBool "decodeChunked (encodeChunkedBy k s) = SOME s for every k"
                 (true, allOf (String.size body + 2) (fn k => Http.decodeChunked (Http.encodeChunkedBy k body) = SOME body))
      val () = checkBool "decodeChunkedFull (encodeChunkedBy k s) for every k, with bytes after"
                 (true, allOf (String.size body + 2) (fn k =>
                    case Http.decodeChunkedFull (Http.encodeChunkedBy k body ^ "tail") of
                        SOME {body = b, rest = "tail", trailers} => b = body andalso Headers.size trailers = 0
                      | _ => false))
      val () = checkBool "every proper prefix of a chunked body is Incomplete"
                 (true, let val enc = Http.encodeChunkedWithTrailers 7 body tr
                        in allOf (String.size enc) (fn k => full (String.substring (enc, 0, k)) = "Incomplete") end)
      val () = checkBool "the two decoders agree on bodies without extensions"
                 (true, let val enc = Http.encodeChunkedWithTrailers 5 body tr
                        in allOf (String.size enc + 1) (fn k =>
                             let val p = String.substring (enc, 0, k)
                             in Http.decodeChunked p = Option.map #body (Http.decodeChunkedFull p) end)
                        end)
    in
      ()
    end

  fun limitTests () =
    let
      fun lim h n b = {maxHeadBytes = h, maxHeaders = n, maxBody = b}
      fun rdl l s = showReadReq (Http.readRequest l s)
      val head = "GET / HTTP/1.1\r\nHost: x\r\n\r\n"      (* 27 bytes *)
      val () = section "limits"
      val () = checkInt "size of the sample head" (27, String.size head)
      val () = checkBool "defaultLimits" (true, Http.defaultLimits = {maxHeadBytes = 65536, maxHeaders = 100, maxBody = 2147483647})
      val () = checkBool "noLimits" (true, Http.noLimits = {maxHeadBytes = 2147483647, maxHeaders = 2147483647, maxBody = 2147483647})
      val () = checkString "head exactly at the limit" ("GET / HTTP/1.1 [Host=x] \"\" + \"\"", rdl (lim 27 10 10) head)
      val () = checkString "head one byte over" ("TooLarge", rdl (lim 26 10 10) head)
      val () = checkString "bytes after the head do not count" ("GET / HTTP/1.1 [Host=x] \"\" + \"zzzzzzzzzz\"", rdl (lim 27 10 10) (head ^ "zzzzzzzzzz"))
      val () = checkString "an unfinished head within the limit" ("Incomplete", rdl (lim 27 10 10) "GET / HTTP/1.1\r\nHost: x\r\n")
      val () = checkString "an unfinished head over the limit" ("TooLarge", rdl (lim 20 10 10) "GET / HTTP/1.1\r\nHost: x\r\n")
      val () = checkString "a long line without an end" ("TooLarge", rdl (lim 64 10 10) (String.implode (List.tabulate (65, fn _ => #"A"))))
      val () = checkString "an error inside the limit wins" ("BadHeaderName(A B)", rdl (lim 30 10 10) "GET / HTTP/1.1\r\nA B\r\nHost: xxxxxxxxxxxxxxxxxxxxxxxxx\r\n\r\n")
      val () = checkString "an error beyond the limit is TooLarge" ("TooLarge", rdl (lim 20 10 10) "GET / HTTP/1.1\r\nHost: xxxxxxxxxxxxxxxxxxxxxxxxx\r\nA B\r\n\r\n")
      val () = checkString "header count at the limit" ("GET / HTTP/1.1 [A=1,B=2] \"\" + \"\"", rdl (lim 100 2 10) "GET / HTTP/1.1\r\nA: 1\r\nB: 2\r\n\r\n")
      val () = checkString "header count over the limit" ("TooLarge", rdl (lim 100 1 10) "GET / HTTP/1.1\r\nA: 1\r\nB: 2\r\n\r\n")
      val () = checkString "Content-Length at the limit" ("POST / HTTP/1.1 [Content-Length=3] \"abc\" + \"\"", rdl (lim 100 5 3) "POST / HTTP/1.1\r\nContent-Length: 3\r\n\r\nabc")
      val () = checkString "Content-Length over the limit, before any body arrives" ("TooLarge", rdl (lim 100 5 2) "POST / HTTP/1.1\r\nContent-Length: 3\r\n\r\n")
      val ch = "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
      val () = checkString "chunked body at the limit" ("POST / HTTP/1.1 [Transfer-Encoding=chunked] \"abcd\" + \"\"", rdl (lim 100 5 4) (ch ^ "2\r\nab\r\n2\r\ncd\r\n0\r\n\r\n"))
      val () = checkString "chunked body over the limit" ("TooLarge", rdl (lim 100 5 3) (ch ^ "2\r\nab\r\n2\r\ncd\r\n0\r\n\r\n"))
      val () = checkString "a huge chunk size is refused when announced" ("TooLarge", rdl (lim 100 5 1000) (ch ^ "7fffffff\r\n"))
      val () = checkString "trailer count over the limit" ("TooLarge", rdl (lim 100 1 10) (ch ^ "0\r\nA: 1\r\nB: 2\r\n\r\n"))
      val () = checkString "trailer section over the limit" ("TooLarge", rdl (lim 50 5 10) (ch ^ "0\r\nA: " ^ String.implode (List.tabulate (60, fn _ => #"z")) ^ "\r\n\r\n"))
      val () = checkString "chunk-size line over the limit" ("TooLarge", rdl (lim 50 5 10) (ch ^ "1;x=" ^ String.implode (List.tabulate (60, fn _ => #"z")) ^ "\r\na\r\n0\r\n\r\n"))
      val () = checkString "until-close body at the limit" ("HTTP/1.1 200 OK [] \"abc\" + \"\"",
                 showReadResp (Http.readResponse (lim 100 5 3) {requestMethod = "GET", eof = true} "HTTP/1.1 200 OK\r\n\r\nabc"))
      val () = checkString "until-close body over the limit" ("TooLarge",
                 showReadResp (Http.readResponse (lim 100 5 2) {requestMethod = "GET", eof = true} "HTTP/1.1 200 OK\r\n\r\nabc"))
      val () = checkString "zero limits refuse everything" ("TooLarge", rdl (lim 0 0 0) head)
    in
      ()
    end

  fun parserTests () =
    let
      val chunkedReq = "POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5;x=1\r\npedia\r\n0\r\nX-T: 1\r\n\r\n"
      val lenReq = "PUT /p HTTP/1.1\r\nHost: h\r\nContent-Length: 12\r\n\r\nhello\r\n\r\nabc"
      val () = section "parser: events"
      val () = checkString "request without a body"
                 ("Req(GET / [Host=x]) End", trace (reqParser dl) ["GET / HTTP/1.1\r\nHost: x\r\n\r\n"] false)
      val () = checkString "Content-Length request"
                 ("Req(PUT /p [Host=h,Content-Length=12]) Body(hello\\r\\n\\r\\nabc) End", trace (reqParser dl) [lenReq] false)
      val () = checkString "chunked request with trailers"
                 ("Req(POST /c [Transfer-Encoding=chunked]) Body(Wikipedia) Trailers(X-T=1) End", trace (reqParser dl) [chunkedReq] false)
      val () = checkString "chunks arrive as separate events when fed whole"
                 ("Req(POST /c [Transfer-Encoding=chunked]),Body(Wiki),Body(pedia),Trailers(X-T=1),End",
                  String.concatWith "," (List.map showEvent (#2 (Http.Parser.feed (reqParser dl) chunkedReq))))
      val () = checkString "body data is reported as it arrives"
                 ("Req(PUT /p [Content-Length=4])|Body(ab)|Body(c)|Body(d),End",
                  let
                    val (s1, e1) = Http.Parser.feed (reqParser dl) "PUT /p HTTP/1.1\r\nContent-Length: 4\r\n\r\n"
                    val (s2, e2) = Http.Parser.feed s1 "ab"
                    val (s3, e3) = Http.Parser.feed s2 "c"
                    val (_, e4) = Http.Parser.feed s3 "dNEXT"
                    fun sh evs = String.concatWith "," (List.map showEvent evs)
                  in String.concatWith "|" [sh e1, sh e2, sh e3, sh e4] end)
      val () = checkString "nothing is reported for an empty piece" ("", trace (reqParser dl) ["", "", ""] false)
      val () = checkString "response with Content-Length"
                 ("Resp(200 [Content-Length=2]) Body(hi) End", trace (respParser dl "GET") ["HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nhi"] false)
      val () = checkString "response to HEAD" ("Resp(200 [Content-Length=2]) End", trace (respParser dl "HEAD") ["HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n"] false)
      val () = checkString "until-close response, not finished" ("Resp(200 []) Body(abc)", trace (respParser dl "GET") ["HTTP/1.1 200 OK\r\n\r\nabc"] false)
      val () = checkString "until-close response, finished" ("Resp(200 []) Body(abcdef) End", trace (respParser dl "GET") ["HTTP/1.1 200 OK\r\n\r\nabc", "def"] true)
      val () = checkString "until-close response with no body" ("Resp(200 []) End", trace (respParser dl "GET") ["HTTP/1.1 200 OK\r\n\r\n"] true)
      val () = checkString "finish in the middle of a head" ("Error(Incomplete)", trace (reqParser dl) ["GET / HT"] true)
      val () = checkString "finish before anything arrived" ("Error(Incomplete)", trace (reqParser dl) [] true)
      val () = checkString "finish in the middle of a body" ("Req(PUT /p [Content-Length=4]) Body(ab) Error(Incomplete)",
                 trace (reqParser dl) ["PUT /p HTTP/1.1\r\nContent-Length: 4\r\n\r\nab"] true)
      val () = checkString "finish after End adds nothing" ("Req(GET / []) End", trace (reqParser dl) ["GET / HTTP/1.1\r\n\r\n"] true)
      val () = checkString "finish after an error adds nothing" ("Error(BadVersion)", trace (reqParser dl) ["GET / HTTP/x\r\n\r\n"] true)
      val () = checkString "an error ends the events" ("Req(POST / [Transfer-Encoding=chunked]) Body(a) Error(BadChunk)",
                 trace (reqParser dl) ["POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n1\r\na\r\nzz\r\n", "more", "1\r\na\r\n"] false)
      val () = checkString "bad framing is reported after the head" ("Req(POST / [Content-Length=x]) Error(BadFraming)",
                 trace (reqParser dl) ["POST / HTTP/1.1\r\nContent-Length: x\r\n\r\n"] false)
      val () = checkString "a body over the limit is refused after the head" ("Req(POST / [Content-Length=9]) Error(TooLarge)",
                 trace (reqParser {maxHeadBytes = 100, maxHeaders = 9, maxBody = 8}) ["POST / HTTP/1.1\r\nContent-Length: 9\r\n\r\n"] false)
      val () = checkString "an until-close body over the limit" ("Resp(200 []) Body(abcd) Error(TooLarge)",
                 trace (respParser {maxHeadBytes = 100, maxHeaders = 9, maxBody = 4} "GET") ["HTTP/1.1 200 OK\r\n\r\nab", "cdef"] true)

      val () = section "parser: state"
      val (s0, _) = Http.Parser.feed (reqParser dl) "GET / HTTP/1.1\r\nHost"
      val () = checkBool "not done in the head" (false, Http.Parser.isDone s0)
      val () = checkBool "no error in the head" (true, Http.Parser.error s0 = NONE)
      val () = checkString "no leftover before End" ("", Http.Parser.leftover s0)
      val (s1, _) = Http.Parser.feed s0 ": x\r\n\r\nGET /2 HT"
      val () = checkBool "done" (true, Http.Parser.isDone s1)
      val () = checkString "leftover after End" ("GET /2 HT", Http.Parser.leftover s1)
      val (s2, e2) = Http.Parser.feed s1 "TP/1.1\r\n\r\n"
      val () = checkInt "no events after End" (0, List.length e2)
      val () = checkString "later bytes join the leftover" ("GET /2 HTTP/1.1\r\n\r\n", Http.Parser.leftover s2)
      val () = checkString "the leftover is the next message" ("Req(GET /2 []) End", trace (reqParser dl) [Http.Parser.leftover s2] false)
      val (s3, _) = Http.Parser.feed (reqParser dl) "BAD\r\n"
      val () = checkBool "error state" (true, Http.Parser.error s3 = SOME Http.BadStartLine)
      val () = checkBool "not done after an error" (false, Http.Parser.isDone s3)
      val (s4, e4) = Http.Parser.feed s3 "GET / HTTP/1.1\r\n\r\n"
      val () = checkInt "no events after an error" (0, List.length e4)
      val () = checkBool "the error stays" (true, Http.Parser.error s4 = SOME Http.BadStartLine)
      val () = checkString "no leftover after an error" ("", Http.Parser.leftover s4)
      val () = checkBool "a state can be fed twice (it is a value)"
                 (true, let val (a, _) = Http.Parser.feed s0 ": x\r\n\r\n"
                            val (b, _) = Http.Parser.feed s0 ": y\r\n\r\nrest"
                        in Http.Parser.leftover a = "" andalso Http.Parser.leftover b = "rest" end)

      val () = section "parser: any cut of the input gives the same events"
      val () = checkBool "chunked request" (true, splitsAgree (fn () => reqParser dl) false chunkedReq)
      val () = checkBool "Content-Length request" (true, splitsAgree (fn () => reqParser dl) false lenReq)
      val () = checkBool "request followed by another" (true, splitsAgree (fn () => reqParser dl) false (lenReq ^ "GET / HTTP/1.1\r\n\r\n"))
      val () = checkBool "bare LF chunked request" (true, splitsAgree (fn () => reqParser dl) false "POST /c HTTP/1.1\nTransfer-Encoding: chunked\n\n3\nabc\n0\nT: 1\n\n")
      val () = checkBool "until-close response" (true, splitsAgree (fn () => respParser dl "GET") true "HTTP/1.1 200 OK\r\nServer: s\r\n\r\nbody\r\nmore")
      val () = checkBool "chunked response" (true, splitsAgree (fn () => respParser dl "GET") true "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n1\r\na\r\n0\r\n\r\n")
      val () = checkBool "every request of the corpus, valid or not"
                 (true, List.all (fn (_, m, _) => splitsAgree (fn () => reqParser dl) false m) requestCorpus)
      val () = checkBool "every request of the corpus, at end of input"
                 (true, List.all (fn (_, m, _) => splitsAgree (fn () => reqParser dl) true m) requestCorpus)
      val () = checkBool "every response of the corpus"
                 (true, List.all (fn (_, m, eof, msg, _) => splitsAgree (fn () => respParser dl m) eof msg) responseCorpus)
      val tight = {maxHeadBytes = 40, maxHeaders = 2, maxBody = 6}
      val () = checkBool "every request of the corpus under tight limits"
                 (true, List.all (fn (_, m, _) => splitsAgree (fn () => reqParser tight) true m) requestCorpus)
      val () = checkBool "every response of the corpus under tight limits"
                 (true, List.all (fn (_, m, _, msg, _) => splitsAgree (fn () => respParser tight m) true msg) responseCorpus)
      (* the parser and readRequest are the same reading *)
      fun viaParser m =
        let
          val (st, evs) = feedAll (reqParser dl) (bytes m) false
          val body = String.concat (List.mapPartial (fn Http.Parser.BodyChunk b => SOME b | _ => NONE) evs)
        in
          case (List.find (fn Http.Parser.Error _ => true | _ => false) evs, evs) of
              (SOME (Http.Parser.Error e), _) => showErr e
            | (_, Http.Parser.RequestHead r :: _) =>
                if Http.Parser.isDone st
                then showReq { method = #method r, target = #target r, version = #version r
                             , headers = #headers r, body = body }
                     ^ " + \"" ^ esc (Http.Parser.leftover st) ^ "\""
                else "Incomplete"
            | _ => "Incomplete"
        end
      val () = checkBool "byte-by-byte parsing gives what readRequest gives, over the corpus"
                 (true, List.all (fn (_, m, _) => viaParser m = rd m) requestCorpus)
    in
      ()
    end

  fun propertyTests () =
    let
      val () = section "properties over generated messages"
      val () = seed := 0w12345
      val reqs = List.tabulate (60, fn _ => genRequest ())
      val resps = List.tabulate (60, fn _ => genResponse ())
      val () = checkInt "generated requests are distinct enough"
                 (60, List.length (List.foldl (fn (r, acc) =>
                        let val s = Http.serializeRequest r
                        in if List.exists (fn x => x = s) acc then acc else s :: acc end) [] reqs))
      val () = checkBool "generated requests pass checkRequest" (true, List.all Http.checkRequest reqs)
      val () = checkBool "generated responses pass checkResponse" (true, List.all Http.checkResponse resps)
      val () = checkBool "parseRequest (serializeRequest m) = m"
                 (true, List.all (fn r => case Http.parseRequest (Http.serializeRequest r) of
                                              SOME r' => showReq r' = showReq r | NONE => false) reqs)
      val () = checkBool "parseResponse (serializeResponse m) = m"
                 (true, List.all (fn r => case Http.parseResponse (Http.serializeResponse r) of
                                              SOME r' => showResp r' = showResp r | NONE => false) resps)
      val () = checkBool "serialize (parse (serialize m)) = serialize m"
                 (true, List.all (fn r => let val s = Http.serializeRequest r
                                          in Option.map Http.serializeRequest (Http.parseRequest s) = SOME s end) reqs)
      val () = checkBool "readRequest (serialize m ^ next) = (m, next)"
                 (true, List.all (fn r => showReadReq (Http.readRequest dl (Http.serializeRequest r ^ "GET /next"))
                                          = showReq r ^ " + \"GET /next\"") reqs)
      val () = checkBool "readResponse (serialize m ^ next) = (m, next)"
                 (true, List.all (fn r => rdResp "GET" false (Http.serializeResponse r ^ "HTTP/1.1 2")
                                          = showResp r ^ " + \"HTTP/1.1 2\"") resps)
      val () = checkBool "decodeBody recovers the body"
                 (true, List.all (fn r => Http.decodeBody (#headers r) (#body r ^ "extra") = SOME (#body r)) reqs)
      val () = checkBool "headers survive: Headers.equal after a round trip"
                 (true, List.all (fn r => case Http.parseRequest (Http.serializeRequest r) of
                                              SOME r' => Headers.equal (#headers r, #headers r') | NONE => false) reqs)
      (* the same messages sent chunked *)
      fun chunkedForm (r : Http.request) k =
        Http.serializeRequest
          { method = #method r, target = #target r, version = #version r
          , headers = Headers.set (Headers.remove (#headers r) "Content-Length") "Transfer-Encoding" "chunked"
          , body = Http.encodeChunkedBy k (#body r) }
      val () = checkBool "a chunked request reads back with the same body, for chunk sizes 1..7"
                 (true, List.all (fn r => allOf 7 (fn i =>
                    case Http.readRequest dl (chunkedForm r (i + 1) ^ "N") of
                        Http.Ok (r', "N") => #body r' = #body r andalso #target r' = #target r
                      | _ => false)) reqs)
      val () = checkBool "every cut of 20 generated requests gives the same events"
                 (true, List.all (fn r => splitsAgree (fn () => reqParser dl) false (Http.serializeRequest r))
                                 (List.take (reqs, 20)))
      val () = checkBool "every cut of 20 generated chunked requests gives the same events"
                 (true, List.all (fn r => splitsAgree (fn () => reqParser dl) false (chunkedForm r 3))
                                 (List.take (reqs, 20)))
      val () = checkBool "random three-way cuts of generated responses give the same events"
                 (true, List.all (fn r =>
                    let
                      val s = Http.serializeResponse r
                      val n = String.size s
                      val a = below (n + 1)
                      val b = a + below (n - a + 1)
                      val whole = trace (respParser dl "GET") [s] false
                    in
                      trace (respParser dl "GET")
                        [String.substring (s, 0, a), String.substring (s, a, b - a), String.extract (s, b, NONE)]
                        false = whole
                    end) resps)
      val () = checkBool "every proper prefix of a generated request is Incomplete"
                 (true, List.all (fn r => let val s = Http.serializeRequest r
                                          in allOf (String.size s) (fn k => rd (String.substring (s, 0, k)) = "Incomplete") end)
                                 (List.take (reqs, 20)))
      (* splitList against a direct construction *)
      val () = checkBool "splitList undoes a join of generated tokens"
                 (true, allOf 50 (fn _ =>
                    let val ms = List.tabulate (below 6, fn _ => "t" ^ genString tokenChars 5)
                    in Headers.splitList (String.concatWith " , " ms) = ms end))
    in
      ()
    end

  fun targetTests () =
    let
      fun showTarget t =
        case t of
            NONE => "NONE"
          | SOME (Http.Origin {path, query}) =>
              "Origin " ^ path ^ (case query of NONE => "" | SOME q => " ?" ^ q)
          | SOME (Http.Absolute u) => "Absolute " ^ Uri.toString u
          | SOME (Http.Authority a) => "Authority " ^ a
          | SOME Http.Asterisk => "Asterisk"
      fun pt s = showTarget (Http.parseTarget s)
      fun req m t hs : Http.request =
        { method = m, target = t, version = "HTTP/1.1", headers = Headers.fromList hs, body = "" }
      fun rt m t = showTarget (Http.requestTarget (req m t []))
      fun eu scheme r =
        case Http.effectiveUri {scheme = scheme} r of NONE => "NONE" | SOME u => Uri.toString u

      val () = section "request targets (RFC 9112 3.2)"
      val () = checkString "origin-form" ("Origin /a/b", pt "/a/b")
      val () = checkString "origin-form with a query" ("Origin /a ?b=c&d", pt "/a?b=c&d")
      val () = checkString "origin-form with an empty query" ("Origin /a ?", pt "/a?")
      val () = checkString "a second ? belongs to the query" ("Origin /a ?b?c", pt "/a?b?c")
      val () = checkString "root" ("Origin /", pt "/")
      val () = checkString "origin-form starting with //" ("Origin //a/b", pt "//a/b")
      val () = checkString "origin-form with a fragment" ("NONE", pt "/a#f")
      val () = checkString "asterisk-form" ("Asterisk", pt "*")
      val () = checkString "authority-form" ("Authority example.com:443", pt "example.com:443")
      val () = checkString "authority-form with an IPv6 literal" ("Authority [::1]:8080", pt "[::1]:8080")
      val () = checkString "authority-form with an IPv4 address" ("Authority 10.0.0.1:80", pt "10.0.0.1:80")
      val () = checkString "authority-form needs a port" ("NONE", pt "example.com")
      val () = checkString "an empty port is not authority-form: a URI with that scheme" ("Absolute example.com:", pt "example.com:")
      val () = checkString "userinfo is not allowed in authority-form" ("NONE", pt "u@example.com:443")
      val () = checkString "absolute-form" ("Absolute http://example.com/a?b", pt "http://example.com/a?b")
      val () = checkString "absolute-form with a port" ("Absolute http://example.com:8080/", pt "http://example.com:8080/")
      val () = checkString "absolute-form without a path" ("Absolute https://example.com", pt "https://example.com")
      val () = checkString "absolute-form of another scheme" ("Absolute urn:isbn:0451450523", pt "urn:isbn:0451450523")
      val () = checkString "absolute-form with a fragment" ("NONE", pt "http://example.com/a#f")
      val () = checkString "relative path" ("NONE", pt "a/b")
      val () = checkString "empty target" ("NONE", pt "")
      val () = checkString "target with a space" ("NONE", pt "/a b")
      val () = checkString "target with a bad escape" ("NONE", pt "http://h/%zz")
      val () = checkString "two asterisks" ("NONE", pt "**")

      val () = section "request targets: method rules"
      val () = checkString "GET with origin-form" ("Origin /a", rt "GET" "/a")
      val () = checkString "GET with absolute-form" ("Absolute http://h/a", rt "GET" "http://h/a")
      val () = checkString "GET with authority-form" ("NONE", rt "GET" "h:443")
      val () = checkString "GET with asterisk-form" ("NONE", rt "GET" "*")
      val () = checkString "OPTIONS with asterisk-form" ("Asterisk", rt "OPTIONS" "*")
      val () = checkString "OPTIONS with origin-form" ("Origin /a", rt "OPTIONS" "/a")
      val () = checkString "CONNECT with authority-form" ("Authority h:443", rt "CONNECT" "h:443")
      val () = checkString "CONNECT with origin-form" ("NONE", rt "CONNECT" "/a")
      val () = checkString "CONNECT with absolute-form" ("NONE", rt "CONNECT" "http://h/")
      val () = checkString "targetUri is unchanged for authority-form"
                 ("example.com", case #scheme (Http.targetUri (req "CONNECT" "example.com:443" [])) of
                                     SOME s => s | NONE => "-")

      val () = section "Host (RFC 9112 3.2)"
      fun hk v hs = Http.hostOk { method = "GET", target = "/", version = v, headers = Headers.fromList hs, body = "" }
      val () = checkBool "one Host" (true, hk "HTTP/1.1" [("Host", "example.com")])
      val () = checkBool "Host with a port" (true, hk "HTTP/1.1" [("host", "example.com:8080")])
      val () = checkBool "Host with an IPv6 literal" (true, hk "HTTP/1.1" [("Host", "[::1]:80")])
      val () = checkBool "empty Host" (true, hk "HTTP/1.1" [("Host", "")])
      val () = checkBool "no Host in HTTP/1.1" (false, hk "HTTP/1.1" [])
      val () = checkBool "no Host in HTTP/1.0" (true, hk "HTTP/1.0" [])
      val () = checkBool "one Host in HTTP/1.0" (true, hk "HTTP/1.0" [("Host", "h")])
      val () = checkBool "two Hosts" (false, hk "HTTP/1.1" [("Host", "a"), ("Host", "a")])
      val () = checkBool "two Hosts in HTTP/1.0" (false, hk "HTTP/1.0" [("Host", "a"), ("host", "b")])
      val () = checkBool "Host with a path" (false, hk "HTTP/1.1" [("Host", "a/b")])
      val () = checkBool "Host with userinfo" (false, hk "HTTP/1.1" [("Host", "u@a")])
      val () = checkBool "Host with a list" (false, hk "HTTP/1.1" [("Host", "a, b")])
      val () = checkBool "Host with a space" (false, hk "HTTP/1.1" [("Host", "a b")])
      val () = checkBool "Host with a non-numeric port" (false, hk "HTTP/1.1" [("Host", "a:b")])
      val () = checkBool "no Host in HTTP/2.0" (false, hk "HTTP/2.0" [])

      val () = section "effective request URI (RFC 9112 3.3)"
      val () = checkString "origin-form and Host" ("http://www.example.org:8080/pub/WWW/TheProject.html",
                 eu "http" (req "GET" "/pub/WWW/TheProject.html" [("Host", "www.example.org:8080")]))
      val () = checkString "origin-form with a query, https" ("https://h/a?b=c", eu "https" (req "GET" "/a?b=c" [("Host", "h")]))
      val () = checkString "asterisk-form" ("https://www.example.org", eu "https" (req "OPTIONS" "*" [("Host", "www.example.org")]))
      val () = checkString "authority-form ignores Host" ("https://h:443", eu "https" (req "CONNECT" "h:443" [("Host", "other")]))
      val () = checkString "absolute-form ignores Host and the scheme" ("http://a.example/x?y", eu "https" (req "GET" "http://a.example/x?y" [("Host", "b.example")]))
      val () = checkString "no Host" ("NONE", eu "http" (req "GET" "/a" []))
      val () = checkString "two Hosts" ("NONE", eu "http" (req "GET" "/a" [("Host", "a"), ("Host", "b")]))
      val () = checkString "empty Host" ("NONE", eu "http" (req "GET" "/a" [("Host", "")]))
      val () = checkString "malformed Host" ("NONE", eu "http" (req "GET" "/a" [("Host", "a/b")]))
      val () = checkString "bad target" ("NONE", eu "http" (req "GET" "a/b" [("Host", "h")]))
      val () = checkString "authority-form with GET" ("NONE", eu "http" (req "GET" "h:443" [("Host", "h")]))
    in
      ()
    end

  fun connectionTests () =
    let
      fun hs l = Headers.fromList l
      fun ka v l = Http.keepAlive {version = v, headers = hs l}
      fun req v l : Http.request =
        { method = "GET", target = "/", version = v, headers = hs l, body = "" }
      val () = section "connection management (RFC 9112 9, RFC 9110 7.6-7.8)"
      val () = checkStringList "connectionTokens" (["keep-alive", "upgrade", "x-foo"],
                 Http.connectionTokens (hs [("Connection", "Keep-Alive, Upgrade"), ("connection", "X-Foo")]))
      val () = checkStringList "connectionTokens without the field" ([], Http.connectionTokens (hs [("Host", "x")]))
      val () = checkBool "HTTP/1.1 persists by default" (true, ka "HTTP/1.1" [])
      val () = checkBool "HTTP/1.1 with close" (false, ka "HTTP/1.1" [("Connection", "close")])
      val () = checkBool "close in any case and position" (false, ka "HTTP/1.1" [("Connection", "foo, CLOSE")])
      val () = checkBool "close on a second line" (false, ka "HTTP/1.1" [("Connection", "foo"), ("Connection", "close")])
      val () = checkBool "a token that only contains close" (true, ka "HTTP/1.1" [("Connection", "closed")])
      val () = checkBool "HTTP/1.0 closes by default" (false, ka "HTTP/1.0" [])
      val () = checkBool "HTTP/1.0 with keep-alive" (true, ka "HTTP/1.0" [("Connection", "Keep-Alive")])
      val () = checkBool "HTTP/1.0 with keep-alive and close" (false, ka "HTTP/1.0" [("Connection", "keep-alive, close")])
      val () = checkBool "HTTP/1.1 with keep-alive" (true, ka "HTTP/1.1" [("Connection", "keep-alive")])
      val () = checkBool "HTTP/1.2" (true, ka "HTTP/1.2" [])
      val () = checkBool "HTTP/0.9" (false, ka "HTTP/0.9" [("Connection", "keep-alive")])
      val () = checkBool "a malformed version" (false, ka "HTTP/x" [])
      val () = checkStringList "upgradeProtocols" (["websocket", "HTTP/2.0"],
                 Http.upgradeProtocols (req "HTTP/1.1" [("Connection", "Upgrade"), ("Upgrade", "websocket, HTTP/2.0")]))
      val () = checkStringList "Upgrade without Connection: upgrade is ignored" ([],
                 Http.upgradeProtocols (req "HTTP/1.1" [("Upgrade", "websocket")]))
      val () = checkStringList "Connection: upgrade without Upgrade" ([],
                 Http.upgradeProtocols (req "HTTP/1.1" [("Connection", "upgrade")]))
      val () = checkBool "expectsContinue" (true, Http.expectsContinue (req "HTTP/1.1" [("Expect", "100-continue")]))
      val () = checkBool "expectsContinue ignores case" (true, Http.expectsContinue (req "HTTP/1.1" [("expect", "100-Continue")]))
      val () = checkBool "expectsContinue in HTTP/1.0" (false, Http.expectsContinue (req "HTTP/1.0" [("Expect", "100-continue")]))
      val () = checkBool "expectsContinue without the field" (false, Http.expectsContinue (req "HTTP/1.1" []))
      val () = checkBool "another expectation" (false, Http.expectsContinue (req "HTTP/1.1" [("Expect", "200-ok")]))
      val () = checkString "stripHopByHop"
                 ("Host=x,Accept=*/*",
                  showHeaders (Http.stripHopByHop (hs
                    [("Host", "x"), ("Connection", "keep-alive, X-Private"), ("Keep-Alive", "timeout=5"),
                     ("Accept", "*/*"), ("x-private", "1"), ("TE", "trailers"), ("Upgrade", "h2c"),
                     ("Proxy-Connection", "keep-alive"), ("Transfer-Encoding", "chunked"),
                     ("Content-Length", "3")])))
      val () = checkString "stripHopByHop with nothing to remove" ("Host=x,Accept=*/*",
                 showHeaders (Http.stripHopByHop (hs [("Host", "x"), ("Accept", "*/*")])))
    in
      ()
    end

  (* ---- regression tests for the review of this round ---- *)

  fun rep n s = String.concat (List.tabulate (n, fn _ => s))

  (* Feed s one byte per call. Returns the final state, the number of events
     and the number of body bytes reported (the events are not kept, so the
     check itself is linear). *)
  fun feedBytewise st s =
    let
      val n = String.size s
      fun count ([], c, b) = (c, b)
        | count (Http.Parser.BodyChunk x :: evs, c, b) = count (evs, c + 1, b + String.size x)
        | count (_ :: evs, c, b) = count (evs, c + 1, b)
      fun loop i st c b =
        if i >= n then (st, c, b)
        else
          let val (st, evs) = Http.Parser.feed st (String.str (String.sub (s, i)))
              val (c, b) = count (evs, c, b)
          in loop (i + 1) st c b end
    in
      loop 0 st 0 0
    end

  fun showState st =
    String.concat [ Bool.toString (Http.Parser.isDone st), "/"
                  , case Http.Parser.error st of NONE => "-" | SOME e => showErr e
                  , "/", esc (Http.Parser.leftover st) ]

  fun performanceTests () =
    let
      val () = section "review M1: chunked decoding is linear in the number of chunks"
      (* With the quadratic reader these took minutes: each chunk copied the
         rest of the buffer. *)
      val many = 500000
      val tiny = rep many "1\r\na\r\n" ^ "0\r\n\r\n"
      val () = checkInt "decodeChunkedFull: 500,000 one-byte chunks in one buffer"
                 (many, case Http.decodeChunkedFull tiny of
                            SOME {body, ...} => String.size body | NONE => ~1)
      val () = checkString "readRequest: 500,000 one-byte chunks in one buffer"
                 ("500000 + GET",
                  case Http.readRequest dl ("POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n" ^ tiny ^ "GET") of
                      Http.Ok (r, rest) => Int.toString (String.size (#body r)) ^ " + " ^ rest
                    | Http.Err e => showErr e)
      val () = checkString "readResponse: 500,000 one-byte chunks in one buffer"
                 ("500000 + ",
                  case Http.readResponse dl {requestMethod = "GET", eof = false}
                         ("HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n" ^ tiny) of
                      Http.Ok (r, rest) => Int.toString (String.size (#body r)) ^ " + " ^ rest
                    | Http.Err e => showErr e)
      val () = checkBool "decodeBodyE: 500,000 one-byte chunks"
                 (true, case Http.decodeBodyE (Headers.fromList [("Transfer-Encoding", "chunked")]) tiny of
                            Http.Ok b => String.size b = many | Http.Err _ => false)
      val big = rep 131072 "0123456789abcdef0123456789abcdef0123456789abcdef0123456789ABCDEF"   (* 8 MiB *)
      val () = checkBool "an 8 MiB body in 1 KiB chunks decodes to itself"
                 (true, case Http.decodeChunkedFull (Http.encodeChunkedBy 1024 big) of
                            SOME {body, rest, ...} => body = big andalso rest = "" | NONE => false)
      val () = checkBool "the old and the new reader agree on it"
                 (true, Http.decodeChunked (Http.encodeChunkedBy 1024 big) = SOME big)

      val () = section "review S1: feeding small pieces costs time in proportion to the bytes"
      (* One byte per feed. Re-parsing the unfinished element on every call
         made each of these quadratic (hours at these sizes). *)
      val np = fn () => reqParser Http.noLimits
      val field = "X-Field-Name-0000: 0123456789012345678901234567890123456789012\r\n"   (* 64 bytes *)
      val bigHead = "GET / HTTP/1.1\r\n" ^ rep 16384 field ^ "\r\n"
      val (st, c, _) = feedBytewise (np ()) bigHead
      val () = checkString "a 1 MiB head, one byte per feed" ("2 true/-/", Int.toString c ^ " " ^ showState st)
      val () = checkBool "the same head in one piece gives the same request"
                 (true, case (Http.Parser.feed (np ()) bigHead, Http.parseRequestE bigHead) of
                            ((_, [Http.Parser.RequestHead a, Http.Parser.End]), Http.Ok b) =>
                              Headers.size (#headers a) = 16384
                              andalso Headers.equal (#headers a, #headers b)
                          | _ => false)
      val chunkedHead = "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
      val (st, _, _) = feedBytewise (np ()) (chunkedHead ^ "0\r\n" ^ rep 16384 field ^ "\r\n")
      val () = checkString "a 1 MiB trailer section, one byte per feed" ("true/-/", showState st)
      val (st, _, b) = feedBytewise (np ()) (chunkedHead ^ "1;x=" ^ rep 65536 "abcdefghijklmnop" ^ "\r\na\r\n0\r\n\r\n")
      val () = checkString "a 1 MiB chunk-size line, one byte per feed" ("1 true/-/", Int.toString b ^ " " ^ showState st)
      val (st, _, b) = feedBytewise (np ()) (chunkedHead ^ rep 300000 "1\r\na\r\n" ^ "0\r\n\r\n")
      val () = checkString "300,000 one-byte chunks, one byte per feed" ("300000 true/-/", Int.toString b ^ " " ^ showState st)
      val (st, _, b) = feedBytewise (np ()) ("PUT / HTTP/1.1\r\nContent-Length: 1000000\r\n\r\n" ^ rep 62500 "0123456789abcdef")
      val () = checkString "a 1 MB Content-Length body, one byte per feed" ("1000000 true/-/", Int.toString b ^ " " ^ showState st)
      val tail = rep 62500 "0123456789abcdef"
      val (st, c, _) = feedBytewise (np ()) ("GET / HTTP/1.1\r\n\r\n" ^ tail)
      val () = checkBool "1 MB after End, one byte per feed, is the leftover"
                 (true, c = 2 andalso Http.Parser.isDone st andalso Http.Parser.leftover st = tail)
      (* under the default limits the largest head that is accepted *)
      val head64k = "GET / HTTP/1.1\r\n" ^ rep 1023 field ^ "A: " ^ rep 41 "z" ^ "\r\n\r\n"
      val () = checkInt "size of one field line" (64, String.size field)
      val () = checkInt "a head of exactly 65536 bytes" (65536, String.size head64k)
      val (st, c, _) = feedBytewise (reqParser dl) head64k
      val () = checkString "under defaultLimits it is refused for its 1024 fields, once it is complete"
                 ("1 false/TooLarge/", Int.toString c ^ " " ^ showState st)
      val (st, c, _) = feedBytewise (reqParser {maxHeadBytes = 65536, maxHeaders = 1024, maxBody = 0}) head64k
      val () = checkString "and with maxHeaders = 1024 it is read" ("2 true/-/", Int.toString c ^ " " ^ showState st)
      val (st, c, _) = feedBytewise (reqParser {maxHeadBytes = 65535, maxHeaders = 1024, maxBody = 0}) head64k
      val () = checkString "one byte less of maxHeadBytes refuses it" ("1 false/TooLarge/", Int.toString c ^ " " ^ showState st)
    in
      ()
    end

  fun reviewTests () =
    let
      fun hs l = Headers.fromList l
      fun full s = showFull (Http.decodeChunkedFullE s)
      fun req v l : Http.request =
        { method = "POST", target = "/", version = v, headers = hs l, body = "" }
      fun resp v code l : Http.response =
        { version = v, status = code, reason = "OK", headers = hs l, body = "" }
      fun rf v l = showFraming (Http.requestFraming (req v l))
      fun sf m v code l = showFraming (Http.responseFraming {requestMethod = m} (resp v code l))
      fun storedBy parse msg name =
        case parse msg of
            SOME (r : Http.request) => (case Headers.get (#headers r) name of SOME v => esc v | NONE => "absent")
          | NONE => "NONE"
      fun viaE msg = case Http.parseRequestE msg of Http.Ok r => SOME r | Http.Err _ => NONE

      val () = section "review S2: only SP and HTAB are trimmed (RFC 9110 5.6.3)"
      val smuggled = "3\r\nabc\r\n0\r\n\r\nGET /smuggled HTTP/1.1\r\n\r\n"
      fun te v = "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: " ^ v ^ "\r\n\r\n" ^ smuggled
      fun cl v = "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: " ^ v ^ "\r\n\r\nabcd"
      val () = checkString "Transfer-Encoding: <VT>chunked is not chunked" ("BadFraming", rd (te "\011chunked"))
      val () = checkString "Transfer-Encoding: chunked<VT>" ("BadFraming", rd (te "chunked\011"))
      val () = checkString "Transfer-Encoding: <FF>chunked" ("BadFraming", rd (te "\012chunked"))
      val () = checkString "Transfer-Encoding: chunked<FF>" ("BadFraming", rd (te "chunked\012"))
      val () = checkString "Transfer-Encoding: gzip,<VT>chunked" ("BadFraming", rd (te "gzip,\011chunked"))
      val () = checkString "Transfer-Encoding: chunked, <VT> (a member that is not empty)" ("BadFraming", rd (te "chunked, \011"))
      val () = checkString "SP and HTAB around chunked are still removed"
                 ("POST / HTTP/1.1 [Host=h,Transfer-Encoding=chunked] \"abc\" + \"GET /smuggled HTTP/1.1\\r\\n\\r\\n\"",
                  rd (te " \t chunked\t "))
      val () = checkString "SP and HTAB around a list member are still removed"
                 ("Chunked", rf "HTTP/1.1" [("Transfer-Encoding", "gzip \t,\t chunked")])
      val () = checkString "Content-Length: <FF>3" ("BadFraming", rd (cl "\0123"))
      val () = checkString "Content-Length: <VT>3" ("BadFraming", rd (cl "\0113"))
      val () = checkString "Content-Length: 3<VT>" ("BadFraming", rd (cl "3\011"))
      val () = checkString "Content-Length: 3<FF>" ("BadFraming", rd (cl "3\012"))
      val () = checkString "Content-Length: 3,<VT>3" ("BadFraming", rd (cl "3,\0113"))
      val () = checkString "Content-Length with SP and HTAB" ("POST / HTTP/1.1 [Host=h,Content-Length=3] \"abc\" + \"d\"", rd (cl "\t 3 \t"))
      val () = checkString "the response reader too" ("BadFraming",
                 rdResp "GET" false "HTTP/1.1 200 OK\r\nTransfer-Encoding: \011chunked\r\n\r\n0\r\n\r\n")
      val () = checkString "requestFraming on a stored value" ("Invalid", rf "HTTP/1.1" [("Transfer-Encoding", "\011chunked")])
      val () = checkString "responseFraming on a stored value" ("Invalid", sf "GET" "HTTP/1.1" 200 [("Transfer-Encoding", "chunked\012")])
      val () = checkString "requestFraming, Content-Length" ("Invalid", rf "HTTP/1.1" [("Content-Length", "\0123")])
      (* the pre-existing functions got the same fix *)
      val () = checkString "parseRequest keeps VT in the stored value" ("\\vchunked",
                 storedBy Http.parseRequest (te "\011chunked") "Transfer-Encoding")
      val () = checkString "parseRequestE stores the same" ("\\vchunked",
                 storedBy viaE (te "\011chunked") "Transfer-Encoding")
      val () = checkString "VT and FF at both ends, with SP and HTAB outside them" ("\\f a \\v",
                 storedBy Http.parseRequest "GET / HTTP/1.1\r\nX:  \t\012 a \011\t \r\n\r\n" "X")
      val () = checkString "parseRequest still trims SP and HTAB" ("a  b",
                 storedBy Http.parseRequest "GET / HTTP/1.1\r\nX: \t a  b \t\r\n\r\n" "X")
      val () = checkString "parseResponse keeps FF" ("3\\f",
                 case Http.parseResponse "HTTP/1.1 200 OK\r\nContent-Length: 3\012\r\n\r\nabc" of
                     SOME r => esc (valOf (Headers.get (#headers r) "Content-Length")) | NONE => "NONE")
      val () = checkBool "requestFraming after parseRequest is not Chunked"
                 (true, case Http.parseRequest (te "\011chunked") of
                            SOME r => Http.requestFraming r = Http.Invalid | NONE => false)
      val () = checkBool "decodeBody: <VT>chunked is refused" (true,
                 Http.decodeBody (hs [("Transfer-Encoding", "\011chunked")]) "3\r\nabc\r\n0\r\n\r\n" = NONE)
      val () = checkBool "decodeBody: chunked<FF> is refused" (true,
                 Http.decodeBody (hs [("Transfer-Encoding", "chunked\012")]) "3\r\nabc\r\n0\r\n\r\n" = NONE)
      val () = checkBool "decodeBody: Content-Length <FF>3 is refused" (true,
                 Http.decodeBody (hs [("Content-Length", "\0123")]) "abcd" = NONE)
      val () = checkBool "decodeBody: SP and HTAB are still removed" (true,
                 Http.decodeBody (hs [("Transfer-Encoding", "\t chunked ")]) "3\r\nabc\r\n0\r\n\r\n" = SOME "abc"
                 andalso Http.decodeBody (hs [("Content-Length", " 3\t")]) "abcd" = SOME "abc")
      val () = checkString "decodeBodyE: <VT>chunked" ("BadFraming",
                 showStrRes (Http.decodeBodyE (hs [("Transfer-Encoding", "\011chunked")]) "3\r\nabc\r\n0\r\n\r\n"))
      val () = checkBool "a value with VT at its ends survives serialize and parse" (true,
                 case Http.parseRequest (Http.serializeRequest (req "HTTP/1.1" [("X", "\011v\012")])) of
                     SOME r => Headers.get (#headers r) "X" = SOME "\011v\012" | NONE => false)

      val () = section "review S3: chunked framing needs CRLF (RFC 9112 7.1)"
      val () = checkString "bare LF everywhere" ("BadChunk", full "3\nabc\n0\n\n")
      val () = checkString "bare LF after the chunk data" ("BadChunk", full "3\r\nabc\n0\r\n\r\n")
      val () = checkString "bare LF after the chunk size" ("BadChunk", full "3\nabc\r\n0\r\n\r\n")
      val () = checkString "bare LF after a chunk extension" ("BadChunk", full "2;a\nxx\r\n0\r\n\r\n")
      val () = checkString "bare LF after the last chunk" ("BadChunk", full "3\r\nabc\r\n0\n\r\n")
      val () = checkString "bare LF ending the body" ("BadChunk", full "3\r\nabc\r\n0\r\n\n")
      val () = checkString "bare LF after a trailer field" ("BadChunk", full "3\r\nabc\r\n0\r\nT: 1\n\r\n")
      val () = checkString "bare LF ending the trailer section" ("BadChunk", full "3\r\nabc\r\n0\r\nT: 1\r\n\n")
      val () = checkString "bare CR after the chunk data" ("BadChunk", full "3\r\nabc\r0\r\n\r\n")
      val () = checkString "CR CR LF after the chunk size" ("BadChunk", full "3\r\r\nabc\r\n0\r\n\r\n")
      val () = checkString "bare CR in a quoted extension value" ("BadChunk", full "3;a=\"x\ry\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "NUL in a quoted extension value" ("BadChunk", full "3;a=\"x\000y\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "an escaped CR in a quoted extension value" ("BadChunk", full "3;a=\"x\\\ry\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "an escaped NUL" ("BadChunk", full "3;a=\"x\\\000y\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "DEL in a quoted extension value" ("BadChunk", full "3;a=\"x\127y\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "another control character in one" ("BadChunk", full "3;a=\"x\001y\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "bare CR in an unquoted extension" ("BadChunk", full "3;a\rb\r\nabc\r\n0\r\n\r\n")
      val () = checkString "NUL in an unquoted extension" ("BadChunk", full "3;a\000\r\nabc\r\n0\r\n\r\n")
      val () = checkString "HTAB, SP and obs-text in a quoted value are allowed"
                 ("\"abc\" [] + \"\"", full "3;a=\"x\t y\200\255\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "an escaped quote and backslash are allowed"
                 ("\"abc\" [] + \"\"", full "3;a=\"\\\"\\\\\"\r\nabc\r\n0\r\n\r\n")
      val () = checkString "a bare CR in a trailer value" ("BadHeaderValue(T)", full "0\r\nT: a\rb\r\n\r\n")
      val () = checkString "CRLF throughout" ("\"abc\" [T=1] + \"x\"", full "3\r\nabc\r\n0\r\nT: 1\r\n\r\nx")
      val () = checkString "readRequest: head with bare LF, chunked body with bare LF" ("BadChunk",
                 rd "POST /c HTTP/1.1\nTransfer-Encoding: chunked\n\n3\nabc\n0\n\n")
      val () = checkString "decodeBodyE" ("BadChunk",
                 showStrRes (Http.decodeBodyE (hs [("Transfer-Encoding", "chunked")]) "3\nabc\n0\n\n"))
      val () = checkBool "decodeChunkedFull" (false, optIsSome (Http.decodeChunkedFull "3\nabc\n0\n\n"))
      val () = checkBool "decodeChunked is as it was: bare LF is accepted" (true,
                 Http.decodeChunked "3\nabc\n0\n\n" = SOME "abc"
                 andalso Http.decodeChunked "3\r\nabc\n0\r\n\r\n" = SOME "abc"
                 andalso Http.decodeChunked "3;a=\"x\ry\"\r\nabc\r\n0\r\n\r\n" = SOME "abc")
      val () = checkBool "decodeBody is as it was on them" (true,
                 Http.decodeBody (hs [("Transfer-Encoding", "chunked")]) "3\nabc\n0\n\n" = SOME "abc")
      val () = checkBool "the strict reader cut at any byte"
                 (true, List.all (fn m => splitsAgree (fn () => reqParser dl) true
                                   ("POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n" ^ m))
                          [ "3\nabc\n0\n\n", "3\r\nabc\n0\r\n\r\n", "3\r\nabc\r0\r\n\r\n", "3\r\r\nabc\r\n0\r\n\r\n"
                          , "3;a=\"x\ry\"\r\nabc\r\n0\r\n\r\n", "3\r\nabc\r\n0\r\nT: 1\n\r\n", "3\r\nabc\r\n0\r\n\n"
                          , "3\r\nabc\r\n0\r\nT: 1\r\n\r\nx" ])

      val () = section "review S4: stripHopByHop and Content-Length (RFC 9112 6.3 rule 3)"
      val () = checkString "Content-Length goes when Transfer-Encoding was present" ("Host=h",
                 showHeaders (Http.stripHopByHop (hs [("Host", "h"), ("Content-Length", "3"), ("Transfer-Encoding", "chunked")])))
      val () = checkString "every Content-Length line goes, in any case and order" ("Host=h",
                 showHeaders (Http.stripHopByHop (hs [("transfer-encoding", "gzip"), ("content-length", "3"), ("Host", "h"), ("CONTENT-LENGTH", "4")])))
      val () = checkString "Content-Length alone stays" ("Host=h,Content-Length=3",
                 showHeaders (Http.stripHopByHop (hs [("Host", "h"), ("Content-Length", "3")])))
      val () = checkBool "what is left of a TE+CL request has no framing field" (true,
                 let val out = Http.stripHopByHop (hs [("Content-Length", "6"), ("Transfer-Encoding", "chunked")])
                 in not (Headers.has out "Content-Length") andalso not (Headers.has out "Transfer-Encoding") end)

      val () = section "review S5: Transfer-Encoding in HTTP/1.0 (RFC 9112 6.1)"
      val te10 = [("Connection", "keep-alive"), ("Transfer-Encoding", "chunked")]
      val () = checkString "HTTP/1.0 request with Transfer-Encoding" ("Invalid", rf "HTTP/1.0" te10)
      val () = checkString "even with a Content-Length" ("Invalid", rf "HTTP/1.0" (("Content-Length", "3") :: te10))
      val () = checkString "another coding" ("Invalid", rf "HTTP/1.0" [("Transfer-Encoding", "gzip")])
      val () = checkString "HTTP/0.9" ("Invalid", rf "HTTP/0.9" te10)
      val () = checkString "HTTP/1.0 with Content-Length only" ("Length 3", rf "HTTP/1.0" [("Content-Length", "3")])
      val () = checkString "HTTP/1.0 without framing fields" ("NoBody", rf "HTTP/1.0" [])
      val () = checkString "HTTP/1.1 is not affected" ("Chunked", rf "HTTP/1.1" te10)
      val () = checkString "HTTP/1.2 and HTTP/2.0 are not affected" ("Chunked,Chunked", rf "HTTP/1.2" te10 ^ "," ^ rf "HTTP/2.0" te10)
      val () = checkString "a version that is not HTTP/d.d" ("Invalid", rf "HTTP/x" te10)
      val () = checkString "HTTP/1.0 response with Transfer-Encoding: chunked" ("Invalid", sf "GET" "HTTP/1.0" 200 te10)
      val () = checkString "HTTP/1.0 response with another coding" ("Invalid", sf "GET" "HTTP/1.0" 200 [("Transfer-Encoding", "gzip")])
      val () = checkString "HTTP/1.0 response without it" ("UntilClose", sf "GET" "HTTP/1.0" 200 [])
      val () = checkString "a response that cannot have a body still has none" ("NoBody,NoBody",
                 sf "HEAD" "HTTP/1.0" 200 te10 ^ "," ^ sf "GET" "HTTP/1.0" 304 te10)
      val () = checkString "HTTP/1.1 response" ("Chunked", sf "GET" "HTTP/1.1" 200 te10)
      val () = checkString "readRequest" ("BadFraming",
                 rd "POST / HTTP/1.0\r\nConnection: keep-alive\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n")
      val () = checkString "readResponse" ("BadFraming",
                 rdResp "GET" true "HTTP/1.0 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n")
      val () = checkString "the parser reports it after the head"
                 ("Req(POST / [Transfer-Encoding=chunked]) Error(BadFraming)",
                  trace (reqParser dl) ["POST / HTTP/1.0\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"] false)
      val () = checkBool "keepAlive: HTTP/1.0 with keep-alive and Transfer-Encoding" (false,
                 Http.keepAlive {version = "HTTP/1.0", headers = hs te10})
      val () = checkBool "keepAlive: HTTP/1.0 with keep-alive alone" (true,
                 Http.keepAlive {version = "HTTP/1.0", headers = hs [("Connection", "keep-alive")]})
      val () = checkBool "keepAlive: HTTP/1.0 with keep-alive and Content-Length" (true,
                 Http.keepAlive {version = "HTTP/1.0", headers = hs [("Connection", "keep-alive"), ("Content-Length", "3")]})
      val () = checkBool "keepAlive: HTTP/1.1 with Transfer-Encoding" (true,
                 Http.keepAlive {version = "HTTP/1.1", headers = hs te10})

      val () = section "review notes"
      (* N1 *)
      val seen = ref ([] : string list)
      val kept = Headers.filter (fn (k, _) => (seen := k :: !seen; k <> "B"))
                   (hs [("A", "1"), ("B", "2"), ("C", "3"), ("a", "4")])
      val () = checkStringList "Headers.filter calls the predicate in insertion order" (["A", "B", "C", "a"], List.rev (!seen))
      val () = checkString "and keeps the order" ("A=1,C=3,a=4", showHeaders kept)
      (* N2 *)
      fun hostReq h : Http.request =
        { method = "GET", target = "/", version = "HTTP/1.1", headers = hs [("Host", h)], body = "" }
      fun tgt s = case Http.parseTarget s of
                      NONE => "NONE" | SOME (Http.Origin _) => "Origin" | SOME (Http.Absolute _) => "Absolute"
                    | SOME (Http.Authority _) => "Authority" | SOME Http.Asterisk => "Asterisk"
      val () = checkBool "Host with port 65535" (true, Http.hostOk (hostReq "h:65535"))
      val () = checkBool "Host with port 65536" (false, Http.hostOk (hostReq "h:65536"))
      val () = checkBool "Host with port 0 and with leading zeros" (true,
                 Http.hostOk (hostReq "h:0") andalso Http.hostOk (hostReq "h:000000080"))
      val () = checkBool "Host with a 20-digit port" (false, Http.hostOk (hostReq "h:99999999999999999999"))
      val () = checkBool "Host with a port of zeros then too large" (false, Http.hostOk (hostReq "h:0065536"))
      val () = checkString "authority-form with port 65535 and 65536" ("Authority,false",
                 tgt "h:65535" ^ "," ^ Bool.toString (tgt "h:65536" = "Authority"))
      val () = checkBool "CONNECT to a port that does not exist" (true,
                 Http.requestTarget { method = "CONNECT", target = "h:99999999999", version = "HTTP/1.1"
                                    , headers = Headers.empty, body = "" } = NONE)
      val () = checkBool "effectiveUri refuses such a Host" (true,
                 Http.effectiveUri {scheme = "http"} (hostReq "h:65536") = NONE)
      val () = checkStringList "an http or https target needs a host (RFC 9110 4.2.1)"
                 (["NONE", "NONE", "NONE", "NONE", "NONE", "NONE"],
                  List.map tgt ["http:", "http:/x", "http:///x", "HTTP://", "https:x", "hTTps://:443/"])
      val () = checkStringList "with a host, and other schemes, as before"
                 (["Absolute", "Absolute", "Absolute", "Absolute"],
                  List.map tgt ["http://h", "https://h:443/x?y", "urn:isbn:0", "file:///etc/hosts"])
      val () = checkBool "effectiveUri takes an absolute-form target over the Host field (RFC 9112 3.2.2)" (true,
                 case Http.effectiveUri {scheme = "https"}
                        { method = "GET", target = "http://a.example/p", version = "HTTP/1.1"
                        , headers = hs [("Host", "b.example")], body = "" } of
                     SOME u => Uri.toString u = "http://a.example/p" | NONE => false)
      (* N6 *)
      val neg = {maxHeadBytes = ~1, maxHeaders = ~1, maxBody = ~1}
      val () = checkString "negative limits: an empty piece reports nothing" ("", trace (reqParser neg) [""] false)
      val () = checkString "negative limits: the first byte is too much" ("Error(TooLarge)", trace (reqParser neg) ["", "G"] false)
      val () = checkBool "negative limits: any cut agrees" (true, splitsAgree (fn () => reqParser neg) true "GET / HTTP/1.1\r\n\r\n")
      (* N7 *)
      fun lim h = {maxHeadBytes = h, maxHeaders = 10, maxBody = 10}
      val partial = "GET / HTTP/1.1\r\nHost: x\r\n"   (* 25 bytes, no empty line yet *)
      val () = checkString "an unfinished head of exactly maxHeadBytes is Incomplete"
                 ("Incomplete", showReadReq (Http.readRequest (lim 25) partial))
      val () = checkString "an unfinished head of maxHeadBytes + 1" ("TooLarge", showReadReq (Http.readRequest (lim 24) partial))
      val () = checkString "the parser waits at exactly maxHeadBytes" ("false/-/",
                 showState (#1 (Http.Parser.feed (reqParser (lim 25)) partial)))
      val () = checkString "and fails on the next byte, whatever it is" ("false/TooLarge/",
                 showState (#1 (Http.Parser.feed (#1 (Http.Parser.feed (reqParser (lim 25)) partial)) "\r")))
      val ch = "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n"
      val () = checkString "a chunk-size line of exactly maxHeadBytes" ("POST / HTTP/1.1 [Transfer-Encoding=chunked] \"a\" + \"\"",
                 showReadReq (Http.readRequest (lim 47) (ch ^ "1;x=" ^ rep 41 "z" ^ "\r\na\r\n0\r\n\r\n")))
      val () = checkString "a chunk-size line one byte longer" ("TooLarge",
                 showReadReq (Http.readRequest (lim 47) (ch ^ "1;x=" ^ rep 42 "z" ^ "\r\na\r\n0\r\n\r\n")))

      val () = section "review: one-shot and incremental readings agree at every cut"
      (* Mutated corpus messages: the events, isDone, error and leftover are
         the same for the whole input, for every two-way cut and byte by byte;
         and readRequest is what the parser reports. *)
      val alphabet = "\r\n\r\n :;,=\"\\\t\000\011\012aZ09/.-x\127\200"
      fun mutate s =
        let
          val n = String.size s
          val p = below (n + 1)
          val c = String.str (pick alphabet)
        in
          case below 4 of
              0 => String.substring (s, 0, p) ^ c ^ String.extract (s, p, NONE)
            | 1 => if p < n then String.substring (s, 0, p) ^ String.extract (s, p + 1, NONE) else s
            | 2 => if p < n then String.substring (s, 0, p) ^ c ^ String.extract (s, p + 1, NONE) else s
            | _ => String.substring (s, 0, p)
        end
      val limitSets = [dl, {maxHeadBytes = 40, maxHeaders = 2, maxBody = 6}, {maxHeadBytes = 60, maxHeaders = 3, maxBody = 12}]
      fun viaParser l m =
        let
          val (st, evs) = Http.Parser.feed (reqParser l) m
          val body = String.concat (List.mapPartial (fn Http.Parser.BodyChunk b => SOME b | _ => NONE) evs)
        in
          case (Http.Parser.error st, evs) of
              (SOME e, _) => showErr e
            | (NONE, Http.Parser.RequestHead r :: _) =>
                if Http.Parser.isDone st
                then showReq { method = #method r, target = #target r, version = #version r
                             , headers = #headers r, body = body }
                     ^ " + \"" ^ esc (Http.Parser.leftover st) ^ "\""
                else "Incomplete"
            | _ => "Incomplete"
        end
      fun agree m =
        List.all (fn l =>
          splitsAgree (fn () => reqParser l) false m
          andalso splitsAgree (fn () => reqParser l) true m
          andalso splitsAgree (fn () => respParser l "GET") true m
          andalso viaParser l m = showReadReq (Http.readRequest l m)) limitSets
      val msgs = List.map #2 requestCorpus @ List.map #4 responseCorpus
      val () = checkBool "every corpus message, three limit sets" (true, List.all agree msgs)
      val () = checkBool "three mutations of every corpus message" (true,
                 List.all (fn m => agree (mutate m) andalso agree (mutate (mutate m))
                                   andalso agree (mutate (mutate (mutate m)))) msgs)
      val () = checkBool "parseRequestE and the parser read the same head" (true,
                 List.all (fn m =>
                   let val m = mutate m in
                     case (Http.parseRequestE m, Http.Parser.feed (reqParser Http.noLimits) m) of
                         (Http.Ok a, (_, Http.Parser.RequestHead b :: _)) =>
                           showReq a = showReq { method = #method b, target = #target b, version = #version b
                                               , headers = #headers b, body = #body a }
                       | (Http.Err Http.Incomplete, (st, [])) => Http.Parser.error st = NONE
                       | (Http.Err e, (st, [Http.Parser.Error e'])) => showErr e = showErr e'
                       | _ => false
                   end) (msgs @ msgs @ msgs))
    in
      ()
    end

  fun run () =
    ( headerTests ()
    ; statusTests ()
    ; constructorTests ()
    ; corpusTests ()
    ; framingTests ()
    ; chunkedTests ()
    ; limitTests ()
    ; parserTests ()
    ; propertyTests ()
    ; targetTests ()
    ; connectionTests ()
    ; reviewTests ()
    ; performanceTests () )
end
