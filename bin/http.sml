(* http.sml - command-line front end for sml-http.

     http parse-req             read one request from stdin and describe it
     http parse-resp [METHOD]   read one response from stdin; METHOD is the
                                method of the request it answers (default GET)
     http dechunk               decode a chunked body from stdin to stdout

   Input is read to its end, so a response whose body runs until the
   connection closes is complete. Exit status 0 on success, 1 when the input
   is not a valid message or the arguments are wrong. *)

fun readAll () = TextIO.inputAll TextIO.stdIn

fun err msg = TextIO.output (TextIO.stdErr, msg ^ "\n")

fun fail e = (err ("error: " ^ Http.errorToString e); OS.Process.failure)

fun printHeaders hs =
  List.app (fn (k, v) => print ("header: " ^ k ^ " = " ^ v ^ "\n")) (Headers.toList hs)

fun printTail body rest =
  ( print ("body-bytes: " ^ Int.toString (String.size body) ^ "\n")
  ; if rest = "" then ()
    else print ("trailing-bytes: " ^ Int.toString (String.size rest) ^ "\n") )

fun parseReq () =
  case Http.readRequest Http.defaultLimits (readAll ()) of
      Http.Ok ({ method, target, version, headers, body }, rest) =>
        ( print ("method: " ^ method ^ "\n")
        ; print ("target: " ^ target ^ "\n")
        ; print ("version: " ^ version ^ "\n")
        ; printHeaders headers
        ; printTail body rest
        ; OS.Process.success )
    | Http.Err e => fail e

fun parseResp method =
  case Http.readResponse Http.defaultLimits {requestMethod = method, eof = true} (readAll ()) of
      Http.Ok ({ version, status, reason, headers, body }, rest) =>
        ( print ("version: " ^ version ^ "\n")
        ; print ("status: " ^ Int.toString status ^ "\n")
        ; print ("reason: " ^ reason ^ "\n")
        ; printHeaders headers
        ; printTail body rest
        ; OS.Process.success )
    | Http.Err e => fail e

fun dechunk () =
  case Http.decodeChunkedFullE (readAll ()) of
      Http.Ok { body, ... } => (print body; OS.Process.success)
    | Http.Err e => fail e

fun usage () = (err "usage: http parse-req | parse-resp [METHOD] | dechunk"; OS.Process.failure)

val () =
  OS.Process.exit
    (case CommandLine.arguments () of
         ["parse-req"] => parseReq ()
       | ["parse-resp"] => parseResp "GET"
       | ["parse-resp", method] => parseResp method
       | ["dechunk"] => dechunk ()
       | _ => usage ())
