(* Static-file middleware.

   The middleware only handles GET and HEAD requests whose target maps to a
   regular file below the configured root.  Everything else is passed to the
   next handler.  Paths are decoded exactly once, split on '/', and rejected
   if they contain dot segments, encoded separators, NUL bytes, or control
   characters. Dot-prefixed names are rejected, with a top-level
   [.well-known] as the only exception so that ACME HTTP-01 challenges can be
   served; everything below that directory is publicly served.  Symlinks are
   resolved before opening a file and must still point inside the root.

   Files are streamed from a POSIX file descriptor, so a partial response can
   seek to the first byte instead of reading and discarding the prefix.  Each
   handler produced by [middleware] owns one set of reusable decode, range,
   and read buffers. *)
functor StaticFn(Structs: STATIC_STRUCTS) :>
  STATIC
  where type request = Structs.Server.request
  and type response_writer = Structs.Server.response_writer =
struct
  open Structs

  type request = Server.request
  type response_writer = Server.response_writer
  type handler = request -> response_writer -> unit
  type middleware = handler -> handler

  val chunkSize: Int64.int = 65536

  val initialPathCapacity = 256
  val initialRangeBytes = 128
  val initialRanges = 4

  (* Reusable buffers owned by one application of the middleware.  They must
     not be shared by concurrently running handlers. *)
  type scratch =
    { decoded: CharArray.array ref
    , rangeBytes: Word8Array.array ref
    , ranges: (Int64.int * Int64.int) array ref
    , readBuffer: Word8Array.array
    }

  (* Raised for a target that attempts to leave the root directory or access
     a hidden file. *)
  exception UnsafePath

  (* Raised for a malformed percent escape. *)
  exception MalformedPath

  val forbiddenBody = Byte.stringToBytes "Forbidden\n"
  val badRequestBody = Byte.stringToBytes "Bad Request\n"

  (* The only dot-prefixed name that may be served.  Everything below it is
     public, which is needed for ACME HTTP-01 challenges at
     /.well-known/acme-challenge/<token>. *)
  val wellKnownSegment = ".well-known"

  fun newScratch () =
    { decoded = ref (CharArray.array (initialPathCapacity, #"\000"))
    , rangeBytes = ref (Word8Array.array (initialRangeBytes, 0w0))
    , ranges = ref (Array.array
        (initialRanges, (Int64.fromInt ~1, Int64.fromInt ~1)))
    , readBuffer = Word8Array.array (Int64.toInt chunkSize, 0w0)
    }

  (* Grow a reusable buffer only when the next request needs more room.  The
     old contents do not have to be preserved. *)
  fun nextCapacity current needed initial =
    Int.max (needed, Int.max (initial, 2 * current))

  fun ensureDecodedCapacity (cell: CharArray.array ref) needed =
    let
      val current = !cell
    in
      if needed <= CharArray.length current then
        current
      else
        let
          val size =
            nextCapacity (CharArray.length current) needed initialPathCapacity
          val next = CharArray.array (size, #"\000")
        in
          cell := next;
          next
        end
    end

  fun ensureWord8Capacity (cell: Word8Array.array ref) initial needed =
    let
      val current = !cell
    in
      if needed <= Word8Array.length current then
        current
      else
        let
          val size = nextCapacity (Word8Array.length current) needed initial
          val next = Word8Array.array (size, 0w0)
        in
          cell := next;
          next
        end
    end

  fun ensureRangesCapacity (cell: (Int64.int * Int64.int) array ref) needed =
    let
      val current = !cell
    in
      if needed <= Array.length current then
        current
      else
        let
          val size = nextCapacity (Array.length current) needed initialRanges
          val next = Array.array (size, (Int64.fromInt ~1, Int64.fromInt ~1))
        in
          cell := next;
          next
        end
    end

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

  (* Decode the path portion of [target] into the reusable character buffer in
     [scratch] and return the relative path as a single string.  Segments are
     decoded in place against indices instead of being split into a list of
     strings.  Encoded '/' and '\\' are rejected instead of being turned into
     separators, so the segment structure that was validated stays intact.
     Dot-prefixed names are rejected except for a top-level [.well-known],
     which is required for ACME HTTP-01 challenges. *)
  fun decodePath (scratch: scratch) target (span: Span.t) =
    let
      val start = #offset span
      val stop = start + #len span
      val decoded = ensureDecodedCapacity (#decoded scratch) (#len span)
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
    Int64.fromLarge (Position.toLarge (Posix.FileSys.ST.size info))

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

  fun openFileAttempt path =
    SOME
      (Posix.FileSys.openf
         (path, Posix.FileSys.O_RDONLY, Posix.FileSys.O.flags []))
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
  fun configureLength writer file (size: Int64.int) =
    ( configureHeaders writer file
    ; Server.setHeader writer "Content-Length" (Int64.toString size)
    )

  fun contentRange total first last =
    "bytes " ^ Int64.toString first ^ "-" ^ Int64.toString last ^ "/"
    ^ Int64.toString total

  fun configureRange writer file (total: Int64.int)
    {first: Int64.int, last: Int64.int} =
    ( configureHeaders writer file
    ; Server.setStatus writer 206 "Partial Content"
    ; Server.setHeader writer "Accept-Ranges" "bytes"
    ; Server.setHeader writer "Content-Range" (contentRange total first last)
    ; Server.setHeader writer "Content-Length" (Int64.toString
        (last - first + 1))
    )

  fun readInto fd buffer want =
    Posix.IO.readArr (fd, Word8ArraySlice.slice (buffer, 0, SOME want))

  (* Sends exactly [remaining] bytes.  Returns false when the file ends early,
     which means it shrank after the size was advertised.  The chunk buffer is
     reused across reads; only the vector handed to the writer is fresh. *)
  fun streamCount writer fd buffer (remaining: Int64.int) =
    if remaining <= 0 then
      true
    else
      let
        val want = Int64.min (remaining, chunkSize)
        val got = readInto fd buffer (Int64.toInt want)
      in
        if got = 0 then
          false
        else
          ( Server.writeResponseBodyArr writer
              (Word8ArraySlice.slice (buffer, 0, SOME got))
          ; streamCount writer fd buffer (remaining - Int64.fromInt got)
          )
      end

  (* Consumes [remaining] bytes without sending them, used only when [lseek]
     is unavailable. *)
  fun discardCount fd buffer remaining =
    if remaining <= 0 then
      true
    else
      let
        val want = Int64.min (remaining, chunkSize)
        val got = readInto fd buffer (Int64.toInt want)
      in
        got <> 0 andalso discardCount fd buffer (remaining - Int64.fromInt got)
      end

  (* Position [fd] at [position] with lseek instead of reading and discarding
     the prefix.  This makes suffix and near-end ranges independent of the file
     size.  The descriptor normally refers to a regular file; if the platform
     refuses the seek, fall back to consuming the bytes. *)
  fun skipTo fd buffer (position: Int64.int) =
    if position <= 0 then
      true
    else
      (( ignore (Posix.IO.lseek
           (fd, Position.fromLarge (Int64.toLarge position), Posix.IO.SEEK_SET))
       ; true
       )
       handle
         OS.SysErr _ => discardCount fd buffer position
       | Overflow => discardCount fd buffer position)

  datatype serve_plan =
    Full
  | Partial of {first: Int64.int, last: Int64.int}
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

  (* Pack the Range value into the reusable byte buffer and parse into the
     reusable range array.  Both are valid only until the next range request
     handled by the same middleware instance. *)
  fun parseRangeValue (scratch: scratch) value =
    let
      val length = String.size value
      val buffer =
        ensureWord8Capacity (#rangeBytes scratch) initialRangeBytes length
      val () = Byte.packString (buffer, 0, Substring.full value)
      val capacity = Int.max (1, countCommas value + 1)
      val ranges = ensureRangesCapacity (#ranges scratch) capacity
      val (valid, count) =
        Parser.parseRanges buffer ranges 0 {offset = 0, len = length}
    in
      if valid andalso count > 0 then SOME (ranges, count) else NONE
    end
    handle Parser.Error _ => NONE

  (* Mirrors the server's range resolution so that a streamed range selects the
     same bytes as the buffered path.  A negative first component denotes a
     suffix range and a negative last component an open-ended range. *)
  fun resolveRange (size: Int64.int) (start, finish) =
    let
      val total = size
      val lastIndex = Int64.- (size, 1)
    in
      if Int64.< (start, 0) then
        if not (Int64.< (0, finish)) then
          NONE
        else if not (Int64.< (finish, total)) then
          SOME {first = 0, last = Int64.- (size, 1)}
        else
          SOME {first = Int64.- (total, finish), last = Int64.- (size, 1)}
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
          else SOME {first = start, last = finish}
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

  fun servePlan (scratch: scratch) request size =
    case requestHeader request "range" of
      NONE => Full
    | SOME value =>
        if hasConditionalHeaders request then
          Buffered
        else
          (case parseRangeValue scratch value of
             NONE => Full
           | SOME (ranges, count) =>
               if size = Int64.fromInt 0 then
                 Unsatisfiable
               else if count <> 1 then
                 Buffered
               else
                 case resolveRange size (Array.sub (ranges, 0)) of
                   NONE => Unsatisfiable
                 | SOME range => Partial range)

  fun serveStream writer file (size: Int64.int) fd buffer plan =
    let
      val () =
        case plan of
          Full =>
            ( configureLength writer file size
            ; Server.writeResponseHeaders writer
            ; if Server.bodySuppressed writer then ()
              else if streamCount writer fd buffer size then ()
              else Server.abortResponse writer
            )
        | Partial {first, last} =>
            ( configureRange writer file size {first = first, last = last}
            ; Server.writeResponseHeaders writer
            ; if Server.bodySuppressed writer then
                ()
              else if skipTo fd buffer first then
                if streamCount writer fd buffer (last - first + 1) then ()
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
  fun tryServe (scratch: scratch) root request path =
    (case resolveFile root (decodePath scratch (#target request) path) of
       NONE => NONE
     | SOME (file, info) =>
         let
           val size = fileSize info
         in
           case servePlan scratch request size of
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
                     ("bytes */" ^ Int64.toString size)
                 ; Server.writeResponse writer (Word8Vector.fromList [])
                 ))
           | plan =>
               (case openFileAttempt file of
                  NONE => NONE
                | SOME fd =>
                    SOME (fn writer =>
                      let
                        val () =
                          serveStream writer file size fd (#readBuffer scratch)
                            plan
                      in
                        Posix.IO.close fd
                      end
                      handle e => (Posix.IO.close fd handle _ => (); raise e)))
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
      fun dispatch (next: handler) =
        let
          val scratch = newScratch ()
          fun handleRequest (request: request) (writer: response_writer) =
            if
              #method request <> Method.GET
              andalso #method request <> Method.HEAD
            then
              next request writer
            else
              case classifyTarget (#target request) of
                Skip => next request writer
              | BadTarget =>
                  ( Server.setStatus writer 400 "Bad Request"
                  ; Server.writeResponse writer badRequestBody
                  )
              | Target path =>
                  (case tryServe scratch root request path of
                     NONE => next request writer
                   | SOME serve => serve writer)
        in
          handleRequest
        end
    in
      dispatch
    end

  val serve = middleware
end
