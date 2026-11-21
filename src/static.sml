(* Static-file middleware.

   The middleware only handles GET and HEAD requests whose target maps to a
   regular file below the configured root.  Everything else is passed to the
   next handler.  Paths are decoded exactly once, split on '/', and rejected
   if they contain dot segments, encoded separators, NUL bytes, or control
   characters. Dot-prefixed names are rejected, with a top-level
   [.well-known] as the only exception so that ACME HTTP-01 challenges can be
   served.  Symlinks are resolved before opening a file and must still point
   inside the root. *)
functor StaticFn(Server: SERVER) :>
  STATIC
  where type request = Server.request
  and type response_writer = Server.response_writer =
struct
  type request = Server.request
  type response_writer = Server.response_writer
  type handler = request -> response_writer -> unit
  type middleware = handler -> handler

  val chunkSize = 65536

  (* Raised for a target that attempts to leave the root directory or access
     a hidden file. *)
  exception UnsafePath

  (* Raised for a malformed percent escape. *)
  exception MalformedPath

  val forbiddenBody = Byte.stringToBytes "Forbidden\n"
  val badRequestBody = Byte.stringToBytes "Bad Request\n"

  (* The only dot-prefixed name that may be served.  It is needed for ACME
     HTTP-01 challenges at /.well-known/acme-challenge/<token>. *)
  val wellKnownSegment = ".well-known"

  fun isSeparator ch = ch = #"/" orelse ch = #"\\"

  fun trimTrailingSeparators path =
    let
      val size = String.size path
      fun loop n =
        if n > 1 andalso isSeparator (String.sub (path, n - 1)) then
          loop (n - 1)
        else
          n
      val n = loop size
    in
      if OS.Path.isRoot path then path else String.substring (path, 0, n)
    end

  (* Resolve the root once.  Both [realPath] and [fullPath] are used because
     implementations differ in whether they return an absolute path and in
     whether they resolve symbolic links. *)
  fun canonicalRoot path =
    let
      val resolved = (OS.FileSys.fullPath (OS.FileSys.realPath path))
                     handle _ => OS.FileSys.fullPath path
    in
      trimTrailingSeparators resolved
    end

  fun withinRoot root path =
    let
      (* Ask OS.Path to add its separator, then use that prefix.  This avoids
         hard-coding a platform-specific separator. *)
      val probe = OS.Path.concat (root, "_")
      val prefix = String.substring (probe, 0, String.size probe - 1)
    in
      path = root orelse String.isPrefix prefix path
    end

  fun hexValue ch =
    if ch >= #"0" andalso ch <= #"9" then Char.ord ch - Char.ord #"0"
    else if ch >= #"a" andalso ch <= #"f" then Char.ord ch - Char.ord #"a" + 10
    else if ch >= #"A" andalso ch <= #"F" then Char.ord ch - Char.ord #"A" + 10
    else ~1

  (* Decode the path portion of [target] into one reusable character buffer and
     return the relative path as a single string.  Segments are decoded in
     place against indices instead of being split into a list of strings.
     Encoded '/' and '\\' are rejected instead of being turned into separators,
     so the segment structure that was validated stays intact.  Dot-prefixed
     names are rejected except for a top-level [.well-known], which is required
     for ACME HTTP-01 challenges. *)
  fun decodePath target span =
    let
      val start = #offset span
      val stop = start + #len span
      val decoded = CharArray.array (#len span, #"\000")
      val index = ref start
      val offset = ref 0
      fun decodeSegment () =
        let
          fun loop () =
            if !index >= stop orelse String.sub (target, !index) = #"/" then
              ()
            else
              case String.sub (target, !index) of
                #"%" =>
                  if !index + 2 >= stop then
                    raise MalformedPath
                  else
                    let
                      val high = hexValue (String.sub (target, !index + 1))
                      val low = hexValue (String.sub (target, !index + 2))
                    in
                      if high < 0 orelse low < 0 then
                        raise MalformedPath
                      else
                        let
                          val byte = high * 16 + low
                        in
                          if
                            byte = 0 orelse byte = 47 orelse byte = 92
                            orelse byte < 32 orelse byte = 127
                          then
                            raise UnsafePath
                          else
                            ( CharArray.update (decoded, !offset, Char.chr byte)
                            ; offset := !offset + 1
                            ; index := !index + 3
                            ; loop ()
                            )
                        end
                    end
              | #"/" => raise UnsafePath
              | #"\\" => raise UnsafePath
              | ch =>
                  let
                    val code = Char.ord ch
                  in
                    if code < 32 orelse code = 127 then
                      raise UnsafePath
                    else
                      ( CharArray.update (decoded, !offset, ch)
                      ; offset := !offset + 1
                      ; index := !index + 1
                      ; loop ()
                      )
                  end
        in
          loop ()
        end
      fun isDotSegment first length =
        (length = 1 andalso CharArray.sub (decoded, first) = #".")
        orelse
        (length = 2 andalso CharArray.sub (decoded, first) = #"."
         andalso CharArray.sub (decoded, first + 1) = #".")
      fun isWellKnownSegment first length =
        first = 0 andalso length = String.size wellKnownSegment
        andalso
        let
          fun loop i =
            i >= length
            orelse
            (CharArray.sub (decoded, first + i)
             = String.sub (wellKnownSegment, i) andalso loop (i + 1))
        in
          loop 0
        end
      fun isForbiddenDotSegment first length =
        length > 0 andalso CharArray.sub (decoded, first) = #"."
        andalso not (isWellKnownSegment first length)
      fun loop () =
        if !index >= stop then
          ()
        else if String.sub (target, !index) = #"/" then
          (index := !index + 1; loop ())
        else
          let
            val () =
              if !offset > 0 then
                ( CharArray.update (decoded, !offset, #"/")
                ; offset := !offset + 1
                )
              else
                ()
            val first = !offset
            val () = decodeSegment ()
            val length = !offset - first
          in
            if
              isDotSegment first length
              orelse isForbiddenDotSegment first length
            then raise UnsafePath
            else ();
            loop ()
          end
    in
      loop ();
      if !offset = 0 then
        ""
      else
        CharArraySlice.vector (CharArraySlice.slice
          (decoded, 0, SOME (!offset)))
    end

  (* Strip the query string.  Only origin-form targets are handled.  The path
     stays a span into [target] so it is not copied. *)
  fun targetPathSpan target =
    let
      val length = String.size target
      fun loop i =
        if i >= length then
          {offset = 0, len = length}
        else
          case String.sub (target, i) of
            #"?" => {offset = 0, len = i}
          | #"#" => raise MalformedPath
          | _ => loop (i + 1)
      val span = loop 0
    in
      if #len span = 0 orelse String.sub (target, #offset span) <> #"/" then
        NONE
      else
        SOME span
    end

  datatype target_result = Target of Span.t | Skip | BadTarget

  fun classifyTarget target =
    (case targetPathSpan target of
       NONE => Skip
     | SOME path => Target path)
    handle MalformedPath => BadTarget

  fun resolveCandidate root candidate =
    let
      val canonical = (OS.FileSys.fullPath (OS.FileSys.realPath candidate))
                      handle _ => ""
    in
      if canonical = "" then NONE
      else if withinRoot root canonical then SOME canonical
      else raise UnsafePath
    end

  fun entryInfo path =
    SOME (Posix.FileSys.stat path)
    handle _ => NONE

  fun resolveFile root relative =
    let
      val candidate =
        if relative = "" then root else OS.Path.concat (root, relative)
    in
      case resolveCandidate root candidate of
        NONE => NONE
      | SOME canonical =>
          (case entryInfo canonical of
             NONE => NONE
           | SOME info =>
               if Posix.FileSys.ST.isDir info then
                 let
                   val indexCandidate = OS.Path.concat (canonical, "index.html")
                 in
                   case resolveCandidate root indexCandidate of
                     NONE => NONE
                   | SOME index =>
                       (case entryInfo index of
                          SOME indexInfo =>
                            if Posix.FileSys.ST.isReg indexInfo then
                              SOME (index, indexInfo)
                            else
                              NONE
                        | NONE => NONE)
                 end
               else if Posix.FileSys.ST.isReg info andalso relative <> "" then
                 SOME (canonical, info)
               else
                 NONE)
    end

  fun contentType path =
    let
      val extension =
        case OS.Path.ext path of
          NONE => ""
        | SOME ext => String.map Char.toLower ext
    in
      case extension of
        "html" => "text/html; charset=utf-8"
      | "htm" => "text/html; charset=utf-8"
      | "css" => "text/css; charset=utf-8"
      | "js" => "text/javascript; charset=utf-8"
      | "mjs" => "text/javascript; charset=utf-8"
      | "json" => "application/json"
      | "txt" => "text/plain; charset=utf-8"
      | "md" => "text/markdown; charset=utf-8"
      | "csv" => "text/csv; charset=utf-8"
      | "xml" => "application/xml"
      | "svg" => "image/svg+xml"
      | "png" => "image/png"
      | "jpg" => "image/jpeg"
      | "jpeg" => "image/jpeg"
      | "gif" => "image/gif"
      | "webp" => "image/webp"
      | "ico" => "image/x-icon"
      | "pdf" => "application/pdf"
      | "wasm" => "application/wasm"
      | "mp3" => "audio/mpeg"
      | "wav" => "audio/wav"
      | "ogg" => "audio/ogg"
      | "mp4" => "video/mp4"
      | "webm" => "video/webm"
      | "zip" => "application/zip"
      | "gz" => "application/gzip"
      | "tar" => "application/x-tar"
      | "woff" => "font/woff"
      | "woff2" => "font/woff2"
      | "ttf" => "font/ttf"
      | "otf" => "font/otf"
      | "eot" => "application/vnd.ms-fontobject"
      | _ => "application/octet-stream"
    end

  fun httpDate time =
    Date.fmt "%a, %d %b %Y %H:%M:%S GMT" (Date.fromTimeUniv time)

  fun fileSize info =
    Int.fromLarge (Position.toLarge (Posix.FileSys.ST.size info))

  fun headerNameEquals name headerName =
    String.size name = String.size headerName
    andalso
    let
      fun loop i =
        if
          i >= String.size name
        then true
        else if
          Char.toLower (String.sub (name, i))
          = Char.toLower (String.sub (headerName, i))
        then loop (i + 1)
        else false
    in
      loop 0
    end

  fun readFileAttempt path =
    (let
       val stream = BinIO.openIn path
       val contents = BinIO.inputAll stream
                      handle e => (BinIO.closeIn stream; raise e)
       val () = BinIO.closeIn stream
     in
       SOME contents
     end)
    handle _ => NONE

  fun openInAttempt path =
    SOME (BinIO.openIn path)
    handle _ => NONE

  fun configureHeaders writer file =
    ( Server.setStatus writer 200 "OK"
    ; Server.setHeader writer "Content-Type" (contentType file)
    ; Server.setHeader writer "X-Content-Type-Options" "nosniff"
    ; Server.setHeader writer "Last-Modified"
        (httpDate (OS.FileSys.modTime file))
      handle _ => ()
    )

  (* Streamed responses advertise the size from the initial fstat and send at
     most that many bytes, so a file that grows mid-request cannot overrun the
     declared length.  A file that shrinks is handled by aborting the response,
     which closes the connection. *)
  fun configureLength writer file size =
    ( configureHeaders writer file
    ; Server.setHeader writer "Content-Length" (Int.toString size)
    )

  fun contentRange total first last =
    "bytes " ^ Int.toString first ^ "-" ^ Int.toString last ^ "/"
    ^ Int.toString total

  fun configureRange writer file total {first, last} =
    ( configureHeaders writer file
    ; Server.setStatus writer 206 "Partial Content"
    ; Server.setHeader writer "Content-Range" (contentRange total first last)
    ; Server.setHeader writer "Content-Length" (Int.toString (last - first + 1))
    )

  (* Sends exactly [remaining] bytes.  Returns false when the stream ends
     early, which means the file shrank after the size was advertised. *)
  fun streamCount writer stream remaining =
    if remaining <= 0 then
      true
    else
      let
        val want = Int.min (remaining, chunkSize)
        val chunk = BinIO.inputN (stream, want)
        val got = Word8Vector.length chunk
      in
        if got = 0 then
          false
        else
          ( Server.writeResponseBody writer (Word8VectorSlice.full chunk)
          ; streamCount writer stream (remaining - got)
          )
      end

  (* Consumes [remaining] bytes without sending them.  This is used to position
     a stream at the first byte of a range.  The basis does not expose a
     portable seek on [BinIO.instream], so the skipped bytes are read and
     discarded. *)
  fun skipCount stream remaining =
    if remaining <= 0 then
      true
    else
      let
        val want = Int.min (remaining, chunkSize)
        val chunk = BinIO.inputN (stream, want)
        val got = Word8Vector.length chunk
      in
        got <> 0 andalso skipCount stream (remaining - got)
      end

  datatype serve_plan =
    Full
  | Partial of {first: int, last: int}
  | Unsatisfiable
  | Buffered

  fun requestHeader (request: request) name =
    let
      val bound = Array.length (#headers request)
      fun loop i =
        if i >= bound then
          NONE
        else
          let
            val (headerName, value) = Array.sub (#headers request, i)
          in
            if headerNameEquals name headerName then SOME value
            else loop (i + 1)
          end
    in
      loop 0
    end

  fun countCommas text =
    let
      fun loop i acc =
        if i >= String.size text then acc
        else if String.sub (text, i) = #"," then loop (i + 1) (acc + 1)
        else loop (i + 1) acc
    in
      loop 0 0
    end

  fun parseRangeValue value =
    let
      val length = String.size value
      val buffer = Word8Array.array (length, 0w0)
      val () = Byte.packString (buffer, 0, Substring.full value)
      val capacity = Int.max (1, countCommas value + 1)
      val ranges = Array.array (capacity, (~1, ~1))
      val (valid, count) =
        Parser.parseRanges buffer ranges 0 {offset = 0, len = length}
    in
      if valid andalso count > 0 then SOME (ranges, count) else NONE
    end
    handle Parser.Error _ => NONE

  (* Mirrors the server's range resolution so that a streamed range selects the
     same bytes as the buffered path.  A negative first component denotes a
     suffix range and a negative last component an open-ended range. *)
  fun resolveRange size (start, finish) =
    let
      val total = Int64.fromInt size
      val lastIndex = Int64.fromInt (size - 1)
    in
      if Int64.< (start, 0) then
        if not (Int64.< (0, finish)) then
          NONE
        else if not (Int64.< (finish, total)) then
          SOME {first = 0, last = size - 1}
        else
          SOME {first = Int64.toInt (Int64.- (total, finish)), last = size - 1}
      else if not (Int64.< (start, total)) then
        NONE
      else
        let
          val finish =
            if Int64.< (finish, 0) orelse Int64.< (lastIndex, finish) then
              lastIndex
            else
              finish
        in
          if Int64.< (finish, start) then NONE
          else SOME {first = Int64.toInt start, last = Int64.toInt finish}
        end
    end

  (* A conditional request without a Range can still be streamed: the server
     evaluates preconditions from the response headers when it sends them, and
     [bodySuppressed] tells [serveStream] whether the file read can be skipped.
     If-Range only matters together with Range, so a range request that also
     carries any conditional header falls back to the buffered path.  Multiple
     ranges need it as well to build the multipart body. *)
  fun hasConditionalHeaders request =
    List.exists (fn name => Option.isSome (requestHeader request name))
      [ "if-match"
      , "if-none-match"
      , "if-modified-since"
      , "if-unmodified-since"
      , "if-range"
      ]

  fun servePlan request size =
    case requestHeader request "range" of
      NONE => Full
    | SOME value =>
        if hasConditionalHeaders request then
          Buffered
        else
          (case parseRangeValue value of
             NONE => Full
           | SOME (ranges, count) =>
               if size = 0 then
                 Unsatisfiable
               else if count <> 1 then
                 Buffered
               else
                 case resolveRange size (Array.sub (ranges, 0)) of
                   NONE => Unsatisfiable
                 | SOME range => Partial range)

  fun serveStream writer file size stream plan =
    let
      val () =
        case plan of
          Full =>
            ( configureLength writer file size
            ; Server.writeResponseHeaders writer
            ; if Server.bodySuppressed writer then ()
              else if streamCount writer stream size then ()
              else Server.abortResponse writer
            )
        | Partial {first, last} =>
            ( configureRange writer file size {first = first, last = last}
            ; Server.writeResponseHeaders writer
            ; if Server.bodySuppressed writer then
                ()
              else if skipCount stream first then
                if streamCount writer stream (last - first + 1) then ()
                else Server.abortResponse writer
              else
                Server.abortResponse writer
            )
        | _ => ()
    in
      ignore (Server.finishResponse writer)
    end

  (* Returns [NONE] when the request does not name a regular file below the
     root.  Unsafe and malformed targets get a response so they never fall
     through to an application handler.
  
     Files are streamed in chunks with a Content-Length taken from the initial
     stat.  A single byte range, including a suffix range, is streamed with 206
     Partial Content.  Multiple ranges and range requests that also carry
     conditional headers fall back to loading the file so the server can build
     the multipart body or evaluate the preconditions before streaming.  Plain
     conditional requests are streamed and skip the file read when the response
     is a 304 or 412. *)
  fun tryServe root request target path =
    (case resolveFile root (decodePath target path) of
       NONE => NONE
     | SOME (file, info) =>
         let
           val size = fileSize info
         in
           case servePlan request size of
             Buffered =>
               (case readFileAttempt file of
                  NONE => NONE
                | SOME body =>
                    SOME (fn writer =>
                      ( configureHeaders writer file
                      ; Server.writeResponse writer body
                      )))
           | Unsatisfiable =>
               SOME (fn writer =>
                 ( configureHeaders writer file
                 ; Server.setStatus writer 416 "Range Not Satisfiable"
                 ; Server.setHeader writer "Content-Range"
                     ("bytes */" ^ Int.toString size)
                 ; Server.writeResponse writer (Word8Vector.fromList [])
                 ))
           | plan =>
               (case openInAttempt file of
                  NONE => NONE
                | SOME stream =>
                    SOME (fn writer =>
                      let val () = serveStream writer file size stream plan
                      in BinIO.closeIn stream
                      end
                      handle e => (BinIO.closeIn stream handle _ => (); raise e)))
         end)
    handle
      UnsafePath =>
        SOME (fn writer =>
          ( Server.setStatus writer 403 "Forbidden"
          ; Server.writeResponse writer forbiddenBody
          ))
    | MalformedPath =>
        SOME (fn writer =>
          ( Server.setStatus writer 400 "Bad Request"
          ; Server.writeResponse writer badRequestBody
          ))

  fun middleware rootPath =
    let
      val root = canonicalRoot rootPath
      fun dispatch (next: handler) (request: request) (writer: response_writer) =
        if #method request <> Method.GET andalso #method request <> Method.HEAD then
          next request writer
        else
          case classifyTarget (#target request) of
            Skip => next request writer
          | BadTarget =>
              ( Server.setStatus writer 400 "Bad Request"
              ; Server.writeResponse writer badRequestBody
              )
          | Target path =>
              (case tryServe root request (#target request) path of
                 NONE => next request writer
               | SOME serve => serve writer)
    in
      dispatch
    end

  val serve = middleware
end
