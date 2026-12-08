structure HeaderArray =
  MonoArrayFn(type elem = {header: Headers.t, name: Span.t, value: Span.t})
structure HeaderDynarray = DynamicArrayFn(HeaderArray)

structure ResponseHeaderArray = MonoArrayFn(type elem = Headers.t * string)
structure ResponseHeaderDynArray = DynamicArrayFn(ResponseHeaderArray)

signature TRANSPORT =
sig
  type 'a sock

  val recvArr: 'a sock * Word8ArraySlice.slice -> int
  val sendVec: 'a sock * Word8VectorSlice.slice -> int
  val sendArr: 'a sock * Word8ArraySlice.slice -> int
  val close: 'a sock -> unit
end

signature BACKING =
sig
  type elem
  type t
  val fromList: elem list -> t
end

signature SLICE =
sig
  structure Backing: BACKING
  type slice
  val length: slice -> int
  val full: Backing.t -> slice
  val subslice: slice * int * int option -> slice
end

structure Word8VectorSliceImpl =
struct
  open Word8VectorSlice
  structure Backing = struct open Word8Vector type t = vector end
end
structure Word8ArraySliceImpl =
struct
  open Word8ArraySlice
  structure Backing = struct open Word8Array type t = array end
end

signature SENDER_REQS =
sig
  structure Slice: SLICE
  type 'a sock
  val send: 'a sock * Slice.slice -> int
  exception ConnectionClosed
end

functor SenderFn(Reqs: SENDER_REQS) =
struct
  open Reqs

  fun sendAll socket slice =
    let
      val totalLength = Slice.length slice
      fun loop slice =
        if Slice.length slice = 0 then
          ()
        else
          let
            val sent = send (socket, slice)
          in
            if sent <= 0 then raise ConnectionClosed
            else loop (Slice.subslice (slice, sent, NONE))
          end
    in
      loop slice
    end
end

structure Utils =
struct
  fun trim str =
    let
      val ss = Substring.full str
      val ss = Substring.dropl Char.isSpace ss
      val ss = Substring.dropr Char.isSpace ss
    in
      Substring.string ss
    end

  fun normalize str =
    String.map Char.toLower (trim str)

  fun httpDate () =
    Date.fmt "%a, %d %b %Y %H:%M:%S GMT" (Date.fromTimeUniv (Time.now ()))

  fun statusHasBody status =
    status <> 204 andalso status <> 304
    andalso not (status >= 100 andalso status < 200)
end

structure HeaderUtils =
struct
  (* Header names are case-insensitive.  Built-in names are already
     canonicalized by [Headers.fromSpan], while custom names keep the spelling
     the caller supplied, so only those need a case-insensitive comparison. *)
  fun sameName (Headers.Custom a) (Headers.Custom b) =
        let
          val size = String.size a
          fun loop i =
            i >= size
            orelse
            (Char.toLower (String.sub (a, i)) = Char.toLower (String.sub (b, i))
             andalso loop (i + 1))
        in
          size = String.size b andalso loop 0
        end
    | sameName a b = a = b

  fun nameEquals name (headerName, _) = sameName name headerName

  fun have name headers =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          nameEquals name (ResponseHeaderDynArray.sub (headers, i))
          orelse loop (i + 1)
    in
      loop 0
    end

  fun add name value headers =
    ResponseHeaderDynArray.update
      (headers, ResponseHeaderDynArray.bound headers + 1, (name, value))

  (* Replaces the first matching header and drops any later duplicates, so a
     setHeader after several addHeader calls leaves a single value. *)
  fun set name value headers =
    let
      val bound = ResponseHeaderDynArray.bound headers
      val replaced = ref false
      val out = ref 0
      fun loop i =
        if i > bound then
          ( ResponseHeaderDynArray.truncate (headers, !out)
          ; if !replaced then ()
            else ResponseHeaderDynArray.update (headers, !out, (name, value))
          )
        else
          let
            val entry = ResponseHeaderDynArray.sub (headers, i)
          in
            if nameEquals name entry then
              ( if !replaced then
                  ()
                else
                  ( ResponseHeaderDynArray.update (headers, !out, (name, value))
                  ; replaced := true
                  ; out := !out + 1
                  )
              ; loop (i + 1)
              )
            else
              ( ResponseHeaderDynArray.update (headers, !out, entry)
              ; out := !out + 1
              ; loop (i + 1)
              )
          end
    in
      loop 0
    end

  fun remove name headers =
    let
      val bound = ResponseHeaderDynArray.bound headers
      val out = ref 0
      fun loop i =
        if i > bound then
          ResponseHeaderDynArray.truncate (headers, !out)
        else
          let
            val entry = ResponseHeaderDynArray.sub (headers, i)
          in
            if nameEquals name entry then
              loop (i + 1)
            else
              ( ResponseHeaderDynArray.update (headers, !out, entry)
              ; out := !out + 1
              ; loop (i + 1)
              )
          end
    in
      loop 0
    end

  fun find name headers =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          NONE
        else
          let
            val (headerName, value) = ResponseHeaderDynArray.sub (headers, i)
          in
            if nameEquals name (headerName, value) then SOME value
            else loop (i + 1)
          end
    in
      loop 0
    end

  fun haveToken headers name token =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          let
            val (headerName, value) = ResponseHeaderDynArray.sub (headers, i)
          in
            (nameEquals name (headerName, value)
             andalso
             List.exists (fn part => Utils.normalize part = token)
               (String.fields (fn ch => ch = #",") value)) orelse loop (i + 1)
          end
    in
      loop 0
    end
end

structure ResponseWriter =
struct
  (* A writable response.  Headers are sent lazily: the first call to
     [writeResponseBodyVec] or [writeResponseBodyArr]
     sends them if they have not been sent already, and a
     later call to [writeResponseHeaders] is a no-op.  This allows a handler to
     stream a body without first materializing it in memory. *)
  type t =
    { sendVec: Word8VectorSlice.slice -> unit
    , sendArr: Word8ArraySlice.slice -> unit
    , method: Method.t
    , version: Version.t
    , requestClose: bool
    , requestKeepAlive: bool
    , preconditions: unit -> bool
    , status: int ref
    , reason: string ref
    , ranges: Word8Vector.vector -> Word8Vector.vector
    , headers: ResponseHeaderDynArray.array
    , headersSent: bool ref
    , suppressBody: bool ref
    , chunked: bool ref
    , close: bool ref
    , declaredLength: int option ref
    , bodyBytes: int ref
    , prepared: bool ref
    , finished: bool ref
    , aborted: bool ref
    }

  fun addHeader (writer: t) name value =
    HeaderUtils.add name value (#headers writer)

  fun setHeader (writer: t) name value =
    HeaderUtils.set name value (#headers writer)

  fun removeHeader (writer: t) name =
    HeaderUtils.remove name (#headers writer)

  fun clearHeaders (writer: t) =
    ResponseHeaderDynArray.truncate (#headers writer, 0)

  fun hasHeader (writer: t) name =
    HeaderUtils.have name (#headers writer)

  fun hasToken (writer: t) name token =
    HeaderUtils.haveToken (#headers writer) name token

  fun setStatus (writer: t) status reason =
    (#status writer := status; #reason writer := reason)

  fun writeResponseHeaders (writer as {sendVec, method, version, ...}: t) =
    if !(#headersSent writer) then
      ()
    else
      let
        val () = #headersSent writer := true
        val () =
          if !(#prepared writer) then
            ()
          else
            ( if
                !(#status writer) = 200
                andalso not (hasHeader writer Headers.Accept_Ranges)
              then addHeader writer Headers.Accept_Ranges "bytes"
              else ()
            ; if #preconditions writer () then
                ()
              else
                ( #suppressBody writer := true
                ; removeHeader writer Headers.Transfer_Encoding
                ; if Utils.statusHasBody (!(#status writer)) then
                    setHeader writer Headers.Content_Length "0"
                  else
                    removeHeader writer Headers.Content_Length
                )
            )
        val () =
          if method = Method.HEAD then #suppressBody writer := true else ()
        val () =
          if hasHeader writer Headers.Date then ()
          else addHeader writer Headers.Date (Utils.httpDate ())
        val () =
          if
            Utils.statusHasBody (!(#status writer))
            andalso not (!(#suppressBody writer))
            andalso not (hasHeader writer Headers.Content_Length)
            andalso not (hasHeader writer Headers.Transfer_Encoding)
          then
            case version of
              Version.HTTP_1_1 =>
                ( addHeader writer Headers.Transfer_Encoding "chunked"
                ; #chunked writer := true
                )
            | Version.HTTP_1_0 =>
                ( #close writer := true
                ; setHeader writer Headers.Connection "close"
                )
          else
            ()
        (* A handler may have selected chunked framing explicitly, for example
           when streaming a file without knowing its length up front. *)
        val () =
          if
            Utils.statusHasBody (!(#status writer))
            andalso not (!(#suppressBody writer))
            andalso hasToken writer Headers.Transfer_Encoding "chunked"
          then #chunked writer := true
          else ()
        val shouldClose =
          !(#close writer) orelse hasToken writer Headers.Connection "close"
          orelse
          (case version of
             Version.HTTP_1_0 =>
               not
                 (#requestKeepAlive writer
                  orelse hasToken writer Headers.Connection "keep-alive")
           | Version.HTTP_1_1 => #requestClose writer)
        val () =
          if shouldClose then
            (#close writer := true; setHeader writer Headers.Connection "close")
          else
            case version of
              Version.HTTP_1_0 =>
                setHeader writer Headers.Connection "keep-alive"
            | Version.HTTP_1_1 => ()
        val headers = #headers writer
        val () =
          #declaredLength writer
          :=
          (case HeaderUtils.find Headers.Content_Length headers of
             NONE => NONE
           | SOME value => Int.fromString value)
        val bound = ResponseHeaderDynArray.bound headers
        fun sendHeader i =
          if i > bound then
            ()
          else
            let
              val (name, value) = ResponseHeaderDynArray.sub (headers, i)
            in
              sendVec (Word8VectorSlice.full (Byte.stringToBytes
                (Headers.show name ^ ": " ^ value ^ "\r\n")));
              sendHeader (i + 1)
            end
      in
        sendVec (Word8VectorSlice.full (Byte.stringToBytes
          ("HTTP/1.1 " ^ Int.toString (!(#status writer)) ^ " "
           ^ !(#reason writer) ^ "\r\n")));
        sendHeader 0;
        sendVec (Word8VectorSlice.full (Byte.stringToBytes "\r\n"))
      end
end

functor WriteResponseFn(Slice: SLICE) =
struct
  fun writeResponseBodyRaw (send: Slice.slice -> unit)
    (writer as {sendVec, ...}: ResponseWriter.t) (slice: Slice.slice) =
    let
      val () = ResponseWriter.writeResponseHeaders writer
      val length = Slice.length slice
    in
      if length = 0 then
        ()
      else if not (Utils.statusHasBody (!(#status writer))) then
        ()
      else if !(#suppressBody writer) then
        ()
      else if !(#chunked writer) then
        ( sendVec (Word8VectorSlice.full (Byte.stringToBytes
            (Int.fmt StringCvt.HEX length ^ "\r\n")))
        ; send slice
        ; sendVec (Word8VectorSlice.full (Byte.stringToBytes "\r\n"))
        ; #bodyBytes writer := !(#bodyBytes writer) + length
        )
      else
        case !(#declaredLength writer) of
          NONE =>
            (send slice; #bodyBytes writer := !(#bodyBytes writer) + length)
        | SOME declared =>
            let
              val written = !(#bodyBytes writer)
              val remaining = declared - written
            in
              if remaining <= 0 then
                #close writer := true
              else if length <= remaining then
                (send slice; #bodyBytes writer := written + length)
              else
                ( send (Slice.subslice (slice, 0, SOME remaining))
                ; #bodyBytes writer := declared
                ; #close writer := true
                )
            end
    end

  fun writeResponseBody (send: Slice.slice -> unit) (writer: ResponseWriter.t)
    slice =
    if !(#finished writer) orelse !(#prepared writer) then ()
    else writeResponseBodyRaw send writer slice
end

functor TransportServerFn(Transport: TRANSPORT):
  SERVER
  where type 'a sock = 'a Transport.sock =
struct
  type 'a sock = 'a Transport.sock

  val chunkSize = 1024
  val bufferSize = chunkSize * 4

  val cr: Word8.word = 0w13
  val lf: Word8.word = 0w10
  val comma: Word8.word = 0w44

  val emptyBody = Word8Vector.fromList []
  val notFoundBody = Byte.stringToBytes "Not Found\n"
  val methodNotAllowedBody = Byte.stringToBytes "Method Not Allowed\n"

  exception ConnectionClosed
  exception BadRequest of string
  exception UnsupportedExpectation

  type 'a t =
    { socket: 'a Transport.sock
    , readBuffer: Word8Array.array
    , writeBuffer: Word8Array.array
    , headers: HeaderDynarray.array
    , parsePos: int ref
    , readLength: int ref
    , body: Word8Array.array
    , bodyLen: int ref
    }

  type request =
    { method: Method.t
    , target: string
    , version: Version.t
    , headers: (Headers.t * string) array
    , body: Word8Vector.vector
    }

  (* A writable response.  Headers are sent lazily: the first call to
     [writeResponseBodyVec] or [writeResponseBodyArr]
     sends them if they have not been sent already, and a
     later call to [writeResponseHeaders] is a no-op.  This allows a handler to
     stream a body without first materializing it in memory. *)
  type response_writer = ResponseWriter.t
  type handler = request -> response_writer -> unit
  type middleware = handler -> handler

  fun init (socket: 'a Transport.sock) : 'a t =
    { socket = socket
    , readBuffer = Unsafe.Word8Array.create bufferSize
    , writeBuffer = Unsafe.Word8Array.create bufferSize
    , headers = HeaderDynarray.array
        ( 32
        , { header = Headers.Other
          , name = {len = 0, offset = 0}
          , value = {len = 0, offset = 0}
          }
        )
    , parsePos = ref 0
    , readLength = ref 0
    , body = Unsafe.Word8Array.create chunkSize
    , bodyLen = ref 0
    }

  fun shiftBuffer buffer read n =
    let
      val i = ref 0
    in
      while !i < n do
        ( Unsafe.Word8Array.update (buffer, !i, Unsafe.Word8Array.sub
            (buffer, !read + !i))
        ; i := !i + 1
        );
      read := 0
    end

  fun readChunk ({socket, readBuffer, readLength, ...}: 'a t) =
    let
      val slice = Word8ArraySlice.slice (readBuffer, !readLength, NONE)
      val n = Transport.recvArr (socket, slice)
      val span = {offset = !readLength, len = n}
      val () = readLength := !readLength + n
    in
      span
    end

  (* Moves the unparsed part of the read buffer to the beginning. *)
  fun compact (state as {readBuffer, parsePos, readLength, ...}: 'a t) =
    let
      val remaining = !readLength - !parsePos
    in
      if !parsePos > 0 then
        ( if remaining > 0 then shiftBuffer readBuffer parsePos remaining
          else parsePos := 0
        ; readLength := remaining
        )
      else
        ()
    end

  (* Ensures that at least [n] unparsed bytes are available.  This is only
     useful for small values of [n]; larger bodies are read in pieces. *)
  fun fillAtLeast (state as {parsePos, readLength, ...}: 'a t) n =
    let
      fun loop () =
        if !readLength - !parsePos >= n then
          true
        else
          let
            val () = compact state
            val prevLength = !readLength
            val _ = readChunk state
          in
            if !readLength = prevLength then false else loop ()
          end
    in
      loop ()
    end

  fun hasCRLF ({readBuffer, parsePos, readLength, ...}: 'a t) =
    BufferUtils.findRegisteredNurse readBuffer (!parsePos) (!readLength) >= 0

  datatype request_status = NeedMore | Continue | Close

  (* Parses the request line from the current buffer.  If this is the first
     read (nothing buffered yet) exactly one socket read is performed.  When
     there already is buffered data we read until the line terminator has been
     received. *)
  fun readRequestLine (state as {readBuffer, parsePos, readLength, ...}: 'a t) =
    let
      val hadData = !parsePos < !readLength
      val () =
        if hadData then
          while
            not (hasCRLF state)
            andalso !readLength < Word8Array.length readBuffer
          do let
              val prevLength = !readLength
              val _ = readChunk state
            in
              if !readLength = prevLength then raise ConnectionClosed else ()
            end
        else
          ignore (readChunk state)
      val (requestLine, pos) = Parser.requestLine readBuffer (!parsePos)
      val () = parsePos := pos
    in
      requestLine
    end

  fun parseHeaders
    (state as {readBuffer, readLength, parsePos, headers, ...}: 'a t) =
    let
      fun isBlank () =
        !parsePos + 1 < !readLength
        andalso Unsafe.Word8Array.sub (readBuffer, !parsePos) = cr
        andalso Unsafe.Word8Array.sub (readBuffer, !parsePos + 1) = lf
      fun loop () =
        if
          !parsePos >= !readLength
        then
          NeedMore
        else if
          isBlank ()
        then
          (parsePos := !parsePos + 2; Continue)
        else if
          BufferUtils.findRegisteredNurse readBuffer (!parsePos) (!readLength)
          < 0
        then
          NeedMore
        else
          let
            val (header, pos) = Parser.header readBuffer (!parsePos)
          in
            parsePos := pos;
            HeaderDynarray.update
              (headers, HeaderDynarray.bound headers + 1, header);
            loop ()
          end
    in
      loop ()
      handle Parser.Error Parser.Partial => NeedMore
    end

  fun readAllHeaders (state as {readLength, ...}: 'a t) =
    case parseHeaders state of
      Continue => Continue
    | Close => Close
    | NeedMore =>
        let
          val prevLength = !readLength
          val _ = readChunk state
        in
          if !readLength = prevLength then Close else readAllHeaders state
        end

  fun headerNameMatches readBuffer name {header, name = nameSpan, value = _} =
    header = name
    orelse
    (case (header, name) of
       (Headers.Other, Headers.Custom expected) =>
         Span.equalStringIgnoreCase readBuffer nameSpan expected
     | _ => false)

  fun headerCount ({readBuffer, headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i acc =
        if i > bound then
          acc
        else
          let
            val entry = HeaderDynarray.sub (headers, i)
          in
            loop (i + 1)
              (if headerNameMatches readBuffer name entry then acc + 1 else acc)
          end
    in
      loop 0 0
    end

  fun getHeader (state as {readBuffer, headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i =
        if i > bound then
          NONE
        else
          let
            val entry as {value, ...} = HeaderDynarray.sub (headers, i)
          in
            if headerNameMatches readBuffer name entry then SOME value
            else loop (i + 1)
          end
    in
      loop 0
    end

  fun getHeaderString (state as {readBuffer, ...}: 'a t) name =
    Option.map (Span.toString readBuffer) (getHeader state name)

  (* Names that [Headers.fromSpan] does not recognize are kept as [Other] in
     the parse buffer.  Materializing the request is the point where such a
     name is copied out of the buffer, so it can become a [Headers.Custom]. *)
  fun materializeHeaderName readBuffer {header, name, value = _} =
    case header of
      Headers.Other => Headers.Custom (Span.toString readBuffer name)
    | _ => header

  fun materializeHeaders ({readBuffer, headers, ...}: 'a t) =
    let
      val bound = HeaderDynarray.bound headers
    in
      Array.tabulate (bound + 1, fn i =>
        let
          val entry as {value, ...} = HeaderDynarray.sub (headers, i)
        in
          ( materializeHeaderName readBuffer entry
          , Span.toString readBuffer value
          )
        end)
    end

  fun headerHasToken ({readBuffer, headers, ...}: 'a t) name token =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          let
            val entry as {value, ...} = HeaderDynarray.sub (headers, i)
          in
            if
              headerNameMatches readBuffer name entry
              andalso
              List.exists (fn part => Utils.normalize part = token)
                (String.fields (fn ch => ch = #",")
                   (Span.toString readBuffer value))
            then true
            else loop (i + 1)
          end
    in
      loop 0
    end

  fun getHeaders (state as {readBuffer, headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i acc =
        if i < 0 then
          acc
        else
          let
            val entry as {value, ...} = HeaderDynarray.sub (headers, i)
          in
            loop (i - 1)
              (if headerNameMatches readBuffer name entry then value :: acc
               else acc)
          end
    in
      loop bound []
    end

  fun parseHeaderSpan (state: 'a t) name parser =
    case getHeader state name of
      NONE => NONE
    | SOME span => SOME (parser span) handle Parser.Error _ => NONE

  fun getHeaderValue (state: 'a t) name =
    Option.map (Span.toString (#readBuffer state)) (getHeader state name)

  fun countCommas (buffer: Word8Array.array) (span: Span.t) =
    let
      val start = #offset span
      val stop = start + #len span
      fun loop i count =
        if i >= stop then
          count
        else if Unsafe.Word8Array.sub (buffer, i) = comma then
          loop (i + 1) (count + 1)
        else
          loop (i + 1) count
    in
      loop start 0
    end

  fun getContentLength (state: 'a t) =
    parseHeaderSpan state Headers.Content_Length (fn span =>
      let
        val readBuffer = #readBuffer state
        val endPos = #offset span + #len span
      in
        case
          Parser.ParseInt32.bounded readBuffer
            {startPos = #offset span, endPos = endPos}
        of
          (SOME n, pos) =>
            if pos = endPos andalso Int32.toInt n >= 0 then Int32.toInt n
            else raise (Parser.Error Parser.Malformed)
        | (NONE, _) => raise (Parser.Error Parser.Malformed)
      end)

  fun getContentType state =
    parseHeaderSpan state Headers.Content_Type
      (Parser.parseContentType (#readBuffer state))

  fun getContentRange state =
    parseHeaderSpan state Headers.Content_Range
      (Parser.parseContentRange (#readBuffer state))

  fun getAccept state =
    case getHeader state Headers.Accept of
      NONE => []
    | SOME span =>
        Parser.parseAccept (#readBuffer state) span
        handle Parser.Error _ => []

  fun getWeightedHeader (state: 'a t) name =
    case getHeader state name of
      NONE => []
    | SOME span =>
        Parser.parseWeightedTokens (#readBuffer state) span
        handle Parser.Error _ => []

  fun getAcceptEncoding state = getWeightedHeader state Headers.Accept_Encoding
  fun getAcceptLanguage state = getWeightedHeader state Headers.Accept_Language
  fun getAcceptCharset state = getWeightedHeader state Headers.Accept_Charset
  fun getTransferEncodings state =
    getWeightedHeader state Headers.Transfer_Encoding
  fun getTE state = getWeightedHeader state Headers.TE

  fun getTokenHeader (state: 'a t) name =
    case getHeader state name of
      NONE => []
    | SOME span =>
        Parser.parseTokenList (#readBuffer state) span
        handle Parser.Error _ => []

  fun getConnectionTokens state = getTokenHeader state Headers.Connection
  fun getUpgradeTokens state = getTokenHeader state Headers.Upgrade
  fun getVaryTokens state = getTokenHeader state Headers.Vary
  fun getAcceptRangeTokens state = getTokenHeader state Headers.Accept_Ranges

  (* Parses a Range header into an array of (first, last) pairs.  A negative
     first component denotes a suffix range (the last component is the
     number of bytes requested from the end).  A negative last component
     denotes an open-ended range. *)
  fun getRangeArray (state as {readBuffer, ...}: 'a t) =
    case getHeader state Headers.Range of
      NONE => NONE
    | SOME span =>
        let
          val capacity = Int.max (1, countCommas readBuffer span + 1)
          val ranges = Array.array (capacity, (~1, ~1))
          val (valid, count) = Parser.parseRanges readBuffer ranges 0 span
        in
          if valid andalso count > 0 then SOME (ranges, count) else NONE
        end
        handle Parser.Error _ => NONE

  fun getRanges state =
    case getRangeArray state of
      NONE => NONE
    | SOME (ranges, count) =>
        SOME (List.tabulate (count, fn i => Array.sub (ranges, i)))

  fun getRange state = getRanges state

  fun getETag (state: 'a t) =
    case
      parseHeaderSpan state Headers.ETag (fn span =>
        let val (weak, tag) = Parser.parseETag (#readBuffer state) span
        in (weak, Span.toString (#readBuffer state) tag)
        end)
    of
      SOME tag => SOME tag
    | NONE => NONE

  fun getTagArray (state as {readBuffer, ...}: 'a t) name =
    case getHeader state name of
      NONE => NONE
    | SOME span =>
        let
          val capacity = Int.max (1, countCommas readBuffer span + 1)
          val tags = Array.array (capacity, (false, Span.empty))
          val (condition, tagCount) = Parser.parseIfMatch readBuffer tags 0 span
        in
          SOME (condition, tags, tagCount)
        end
        handle Parser.Error _ => NONE

  fun getTagCondition state name =
    case getTagArray state name of
      NONE => NONE
    | SOME (condition, tags, tagCount) =>
        let
          val readBuffer = #readBuffer state
        in
          SOME (condition, List.tabulate (tagCount, fn i =>
            let val (weak, tag) = Array.sub (tags, i)
            in (weak, Span.toString readBuffer tag)
            end))
        end

  fun getIfMatch state = getTagCondition state Headers.If_Match
  fun getIfNoneMatch state = getTagCondition state Headers.If_None_Match

  fun getIfRange state =
    parseHeaderSpan state Headers.If_Range
      (Parser.parseIfRange (#readBuffer state))

  fun getDateHeader (state: 'a t) name =
    parseHeaderSpan state name (fn span =>
      #1 (Parser.parseDate (#readBuffer state) span))

  fun getDate state = getDateHeader state Headers.Date
  fun getExpires state = getDateHeader state Headers.Expires
  fun getLastModified state = getDateHeader state Headers.Last_Modified
  fun getIfModifiedSince state = getDateHeader state Headers.If_Modified_Since
  fun getIfUnmodifiedSince state =
    getDateHeader state Headers.If_Unmodified_Since

  fun getCacheControl state =
    case getHeader state Headers.Cache_Control of
      NONE => []
    | SOME span =>
        Parser.parseCacheControl (#readBuffer state) span
        handle Parser.Error _ => []

  fun getCookies state =
    case getHeader state Headers.Cookie of
      NONE => []
    | SOME span =>
        Parser.parseCookies (#readBuffer state) span
        handle Parser.Error _ => []

  fun getAuthorization state =
    parseHeaderSpan state Headers.Authorization
      (Parser.parseAuthorization (#readBuffer state))

  fun getProxyAuthorization state =
    parseHeaderSpan state Headers.Proxy_Authorization
      (Parser.parseAuthorization (#readBuffer state))

  fun getRetryAfter state =
    parseHeaderSpan state Headers.Retry_After
      (Parser.parseRetryAfter (#readBuffer state))

  fun expectsContinue state =
    headerHasToken state Headers.Expect "100-continue"

  fun acceptsByteRanges state =
    List.exists (fn token => token = "bytes") (getAcceptRangeTokens state)
    orelse Option.isSome (getRangeArray state)

  (* --------------------------------------------------------------------- *)
  (* Precondition and range evaluation.                                     *)
  (* --------------------------------------------------------------------- *)

  type entity_tag = {weak: bool, tag: string}

  datatype precondition = Proceed | NotModified | PreconditionFailed

  fun strongETagMatch (a: entity_tag) (b: entity_tag) =
    not (#weak a) andalso not (#weak b) andalso #tag a = #tag b

  fun weakETagMatch (a: entity_tag) (b: entity_tag) = #tag a = #tag b

  fun ifMatchConditionSatisfied (readBuffer: Word8Array.array)
    (resource: entity_tag option) (condition: Parser.match_cond)
    (tags: (bool * Span.t) array) (tagCount: int) =
    case (condition, resource) of
      (Parser.Any, _) => Option.isSome resource
    | (Parser.Empty, _) => false
    | (Parser.Tags, NONE) => false
    | (Parser.Tags, SOME current) =>
        if #weak current then
          false
        else
          let
            fun loop i =
              if i >= tagCount then
                false
              else
                let
                  val (weak, tag) = Array.sub (tags, i)
                in
                  (not weak
                   andalso Span.equalString readBuffer tag (#tag current))
                  orelse loop (i + 1)
                end
          in
            loop 0
          end

  fun ifNoneMatchConditionSatisfied (readBuffer: Word8Array.array)
    (resource: entity_tag option) (condition: Parser.match_cond)
    (tags: (bool * Span.t) array) (tagCount: int) =
    case (condition, resource) of
      (Parser.Any, _) => not (Option.isSome resource)
    | (Parser.Empty, _) => true
    | (Parser.Tags, NONE) => true
    | (Parser.Tags, SOME current) =>
        let
          fun loop i =
            if i >= tagCount then
              true
            else
              let
                val (_, tag) = Array.sub (tags, i)
              in
                if Span.equalString readBuffer tag (#tag current) then false
                else loop (i + 1)
              end
        in
          loop 0
        end

  fun ifMatchSatisfied state resource =
    case getTagArray state Headers.If_Match of
      NONE => true
    | SOME (condition, tags, tagCount) =>
        ifMatchConditionSatisfied (#readBuffer state) resource condition tags
          tagCount

  fun ifNoneMatchSatisfied state resource =
    case getTagArray state Headers.If_None_Match of
      NONE => true
    | SOME (condition, tags, tagCount) =>
        ifNoneMatchConditionSatisfied (#readBuffer state) resource condition
          tags tagCount

  fun dateAfter (a: Date.date) (b: Date.date) =
    Time.compare (Date.toTime a, Date.toTime b) = GREATER

  fun unmodifiedSinceSatisfied state lastModified =
    case getIfUnmodifiedSince state of
      NONE => true
    | SOME date =>
        (case lastModified of
           NONE => true
         | SOME modified => not (dateAfter modified date))

  fun modifiedSince state lastModified =
    case getIfModifiedSince state of
      NONE => true
    | SOME date =>
        (case lastModified of
           NONE => true
         | SOME modified => dateAfter modified date)

  fun evaluatePreconditions state
    {etag: entity_tag option, lastModified: Date.date option} =
    let
      val readBuffer = #readBuffer state
    in
      case getTagArray state Headers.If_Match of
        SOME (condition, tags, tagCount) =>
          if ifMatchConditionSatisfied readBuffer etag condition tags tagCount then
            Proceed
          else
            PreconditionFailed
      | NONE =>
          (case getIfUnmodifiedSince state of
             SOME _ =>
               if unmodifiedSinceSatisfied state lastModified then Proceed
               else PreconditionFailed
           | NONE =>
               (case getTagArray state Headers.If_None_Match of
                  SOME (condition, tags, tagCount) =>
                    if
                      ifNoneMatchConditionSatisfied readBuffer etag condition
                        tags tagCount
                    then Proceed
                    else NotModified
                | NONE =>
                    (case getIfModifiedSince state of
                       SOME _ =>
                         if modifiedSince state lastModified then Proceed
                         else NotModified
                     | NONE => Proceed)))
    end

  type byte_range = {first: int, last: int}

  datatype range_selection =
    NoRanges
  | Ranges of byte_range list
  | UnsatisfiableRange

  fun normalizeRange length (start, finish) =
    let
      val size = Int64.fromInt length
      val lastIndex = Int64.fromInt (length - 1)
    in
      if Int64.< (start, 0) then
        let
          val suffix = finish
        in
          if not (Int64.< (0, suffix)) then
            NONE
          else if not (Int64.< (suffix, size)) then
            SOME {first = 0, last = length - 1}
          else
            SOME
              {first = Int64.toInt (Int64.- (size, suffix)), last = length - 1}
        end
      else if not (Int64.< (start, size)) then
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

  fun resolveRanges length ranges =
    let
      val resolved = List.mapPartial (normalizeRange length) ranges
    in
      if null ranges then NoRanges
      else if null resolved then UnsatisfiableRange
      else Ranges resolved
    end

  (* Array based equivalent used on the response path so that ranges do not
     need to be copied into lists first. *)
  datatype range_array_selection =
    NoRangeArray
  | RangeArray of byte_range array * int
  | UnsatisfiableRangeArray

  fun resolveRangeArray length ranges count =
    let
      val resolved = Array.array (count, {first = 0, last = 0})
      fun loop i out =
        if i >= count then
          out
        else
          case normalizeRange length (Array.sub (ranges, i)) of
            NONE => loop (i + 1) out
          | SOME range =>
              ( Unsafe.Array.update (resolved, out, range)
              ; loop (i + 1) (out + 1)
              )
      val resolvedCount = loop 0 0
    in
      if count = 0 then NoRangeArray
      else if resolvedCount = 0 then UnsatisfiableRangeArray
      else RangeArray (resolved, resolvedCount)
    end

  fun sliceBody (body: Word8Vector.vector) {first, last} =
    Word8VectorSlice.vector (Word8VectorSlice.slice (body, first, SOME
      (last - first + 1)))

  fun validateHost (state as {readBuffer, ...}: 'a t) (version: Version.t) =
    let
      fun parse span =
        let
          val endPos = #offset span + #len span
          val (host, pos) = Parser.parseHost readBuffer span
          fun validPort port =
            case port of
              NONE => true
            | SOME port =>
                let val port = Int32.toInt port
                in port >= 0 andalso port <= 65535
                end
        in
          case host of
            SOME (hostName, port) =>
              if
                String.size hostName > 0 andalso pos = endPos
                andalso validPort port
              then SOME (hostName, port)
              else raise (BadRequest "malformed Host header")
          | NONE => raise (BadRequest "malformed Host header")
        end
    in
      case version of
        Version.HTTP_1_0 =>
          (case getHeader state Headers.Host of
             NONE => NONE
           | SOME span => parse span)
      | Version.HTTP_1_1 =>
          (case headerCount state Headers.Host of
             0 => raise (BadRequest "missing Host header")
           | 1 =>
               (case getHeader state Headers.Host of
                  NONE => raise (BadRequest "missing Host header")
                | SOME span => parse span)
           | _ => raise (BadRequest "multiple Host headers"))
    end

  (* Reads exactly [n] bytes from the buffer/socket. *)
  fun takeExact (state as {readBuffer, parsePos, readLength, ...}: 'a t) n =
    let
      fun loop remaining acc =
        if remaining <= 0 then
          List.rev acc
        else if !parsePos < !readLength then
          let
            val available = !readLength - !parsePos
            val take = Int.min (available, remaining)
            val vec = Word8ArraySlice.vector
              (Word8ArraySlice.slice (readBuffer, !parsePos, SOME take))
            val () = parsePos := !parsePos + take
          in
            loop (remaining - take) (vec :: acc)
          end
        else
          let
            val () = compact state
            val prevLength = !readLength
            val _ = readChunk state
          in
            if !readLength = prevLength then raise ConnectionClosed
            else loop remaining acc
          end
    in
      Word8Vector.concat (loop n [])
    end

  (* Returns a body buffer large enough to hold [needed] bytes.  The buffer is
     grown geometrically so that appending a body does not allocate once per
     socket chunk. *)
  fun ensureBodyCapacity current needed =
    let
      val capacity = Word8Array.length current
      fun grow capacity =
        if capacity >= needed then capacity else grow (capacity * 2)
    in
      if needed <= capacity then
        current
      else
        let
          val larger = Unsafe.Word8Array.create (grow capacity)
          val () = Word8Array.copy {src = current, dst = larger, di = 0}
        in
          larger
        end
    end

  (* Appends [n] bytes from the read buffer directly into the body buffer. *)
  fun appendToBody ({readBuffer, parsePos, bodyLen, ...}: 'a t) body n =
    let
      val body = ensureBodyCapacity body (!bodyLen + n)
      val () = Word8ArraySlice.copy
        { src = Word8ArraySlice.slice (readBuffer, !parsePos, SOME n)
        , dst = body
        , di = !bodyLen
        }
    in
      parsePos := !parsePos + n;
      bodyLen := !bodyLen + n;
      body
    end

  (* Reads exactly [n] body bytes into the body buffer. *)
  fun readBodyBytes (state as {parsePos, readLength, bodyLen, ...}: 'a t) body n =
    let
      fun loop body remaining =
        if remaining <= 0 then
          body
        else if !parsePos < !readLength then
          let
            val take = Int.min (!readLength - !parsePos, remaining)
            val body = appendToBody state body take
          in
            loop body (remaining - take)
          end
        else
          let
            val () = compact state
            val prevLength = !readLength
            val _ = readChunk state
          in
            if !readLength = prevLength then raise ConnectionClosed
            else loop body remaining
          end
    in
      loop (ensureBodyCapacity body (!bodyLen + n)) n
    end

  fun readLine (state as {readBuffer, parsePos, ...}: 'a t) =
    let
      val chars = ref []
      fun nextByte () =
        if fillAtLeast state 1 then
          let
            val byte = Unsafe.Word8Array.sub (readBuffer, !parsePos)
            val () = parsePos := !parsePos + 1
          in
            byte
          end
        else
          raise ConnectionClosed
      fun loop () =
        let
          val byte = nextByte ()
        in
          if byte = cr then
            let
              val byte = nextByte ()
            in
              if byte = lf then String.implode (List.rev (!chars))
              else raise (BadRequest "malformed line ending")
            end
          else if byte = lf then
            raise (BadRequest "malformed line ending")
          else
            (chars := Byte.byteToChar byte :: !chars; loop ())
        end
    in
      loop ()
    end

  fun parseChunkSize line =
    let
      val (size, _) =
        Substring.splitl (fn ch => ch <> #";") (Substring.full line)
      val size = Utils.trim (Substring.string size)
    in
      if size = "" then
        raise (BadRequest "empty chunk size")
      else
        case Int.scan StringCvt.HEX Substring.getc (Substring.full size) of
          SOME (n, rest) =>
            if Substring.isEmpty rest andalso n >= 0 then n
            else raise (BadRequest "invalid chunk size")
        | NONE => raise (BadRequest "invalid chunk size")
    end

  fun readTrailers state =
    let val line = readLine state
    in if line = "" then () else readTrailers state
    end

  fun readChunkedBody state body =
    let
      fun loop body =
        let
          val size = parseChunkSize (readLine state)
        in
          if size = 0 then
            (readTrailers state; body)
          else
            let
              val body = readBodyBytes state body size
              val terminator = Byte.bytesToString (takeExact state 2)
              val () =
                if terminator = "\r\n" then ()
                else raise (BadRequest "missing chunk terminator")
            in
              loop body
            end
        end
    in
      loop body
    end

  fun readContentLength (state as {readBuffer, ...}: 'a t) body (span: Span.t) =
    let
      val endPos = #offset span + #len span
    in
      case
        Parser.ParseInt32.bounded readBuffer
          {startPos = #offset span, endPos = endPos}
      of
        (SOME n, pos) =>
          if pos = endPos andalso Int32.toInt n >= 0 then
            readBodyBytes state body (Int32.toInt n)
          else
            raise (Parser.Error Parser.Malformed)
      | (NONE, _) => raise (Parser.Error Parser.Malformed)
    end

  fun readBody (state as {body, bodyLen, ...}: 'a t) =
    let
      val () = bodyLen := 0
      val body =
        if headerHasToken state Headers.Transfer_Encoding "chunked" then
          readChunkedBody state body
        else
          case getHeader state Headers.Content_Length of
            NONE => body
          | SOME span => readContentLength state body span
      val len = !bodyLen
    in
      Word8ArraySlice.vector (Word8ArraySlice.slice (body, 0, SOME len))
    end

  fun drainBody state =
    ignore (readBody state)

  fun reset
    (state as {readBuffer, parsePos, readLength, headers, bodyLen, ...}: 'a t) =
    let
      val remaining = !readLength - !parsePos
    in
      if !parsePos > 0 then
        ( if remaining > 0 then shiftBuffer readBuffer parsePos remaining
          else parsePos := 0
        ; readLength := remaining
        )
      else
        readLength := remaining;
      parsePos := 0;
      HeaderDynarray.truncate (headers, 0);
      bodyLen := 0
    end

  fun parseResponseValue parser value =
    let
      val len = String.size value
      val buffer = Word8Array.array (len, 0w0)
      val () = Byte.packString (buffer, 0, Substring.full value)
    in
      parser buffer {offset = 0, len = len}
    end

  fun headerDate headers name =
    case HeaderUtils.find name headers of
      NONE => NONE
    | SOME value =>
        (SOME
           (parseResponseValue (fn buffer => #1 o Parser.parseDate buffer) value))
        handle Parser.Error _ => NONE

  fun headerEntityTag headers =
    case HeaderUtils.find Headers.ETag headers of
      NONE => NONE
    | SOME value =>
        (SOME
           (parseResponseValue
              (fn buffer =>
                 fn span => let val (weak, tag) = Parser.parseETag buffer span
                            in {weak = weak, tag = Span.toString buffer tag}
                            end) value))
        handle Parser.Error _ => NONE

  fun applyPreconditions state method status reason headers =
    if !status <> 200 then
      true
    else
      let
        val etag = headerEntityTag headers
        val lastModified = headerDate headers Headers.Last_Modified
        val hasValidators = Option.isSome etag orelse Option.isSome lastModified
        fun fail () =
          ( status := 412
          ; reason := "Precondition Failed"
          ; HeaderUtils.remove Headers.Content_Length headers
          ; HeaderUtils.remove Headers.Content_Range headers
          ; false
          )
      in
        if not hasValidators then
          true
        else
          case
            evaluatePreconditions state
              {etag = etag, lastModified = lastModified}
          of
            Proceed => true
          | NotModified =>
              if method = Method.GET orelse method = Method.HEAD then
                ( status := 304
                ; reason := "Not Modified"
                ; HeaderUtils.remove Headers.Content_Length headers
                ; HeaderUtils.remove Headers.Content_Type headers
                ; HeaderUtils.remove Headers.Content_Range headers
                ; false
                )
              else
                fail ()
          | PreconditionFailed => fail ()
      end

  fun ifRangeAllows state headers =
    case getIfRange state of
      NONE => true
    | SOME (Parser.IfRangeETag (weak, tag)) =>
        (case headerEntityTag headers of
           NONE => false
         | SOME current =>
             not weak andalso not (#weak current) andalso #tag current = tag)
    | SOME (Parser.IfRangeDate date) =>
        (case headerDate headers Headers.Last_Modified of
           NONE => false
         | SOME modified => not (dateAfter modified date))

  fun contentRangeValue total {first, last} =
    "bytes " ^ Int.toString first ^ "-" ^ Int.toString last ^ "/"
    ^ Int.toString total

  fun applyRanges state status reason headers body =
    let
      val total = Word8Vector.length body
    in
      if !status <> 200 orelse total = 0 then
        body
      else
        case getRangeArray state of
          NONE => body
        | SOME (ranges, rangeCount) =>
            if not (ifRangeAllows state headers) then
              body
            else
              case resolveRangeArray total ranges rangeCount of
                NoRangeArray => body
              | UnsatisfiableRangeArray =>
                  ( status := 416
                  ; reason := "Range Not Satisfiable"
                  ; HeaderUtils.set Headers.Content_Range
                      ("bytes */" ^ Int.toString total) headers
                  ; HeaderUtils.remove Headers.Content_Length headers
                  ; emptyBody
                  )
              | RangeArray (resolved, 1) =>
                  let
                    val range = Array.sub (resolved, 0)
                    val part = sliceBody body range
                    val () = status := 206
                    val () = reason := "Partial Content"
                    val () =
                      HeaderUtils.set Headers.Content_Range
                        (contentRangeValue total range) headers
                    val () =
                      HeaderUtils.set Headers.Content_Length
                        (Int.toString (Word8Vector.length part)) headers
                  in
                    part
                  end
              | RangeArray (resolved, resolvedCount) =>
                  let
                    val boundary = "mlhttp-byteranges-boundary"
                    val contentType =
                      case HeaderUtils.find Headers.Content_Type headers of
                        SOME value => value
                      | NONE => "application/octet-stream"
                    val ending = "--" ^ boundary ^ "--\r\n"
                    fun makeHeader i =
                      let
                        val range = Array.sub (resolved, i)
                      in
                        "--" ^ boundary ^ "\r\n"
                        ^ Headers.show Headers.Content_Type ^ ": " ^ contentType
                        ^ "\r\n" ^ Headers.show Headers.Content_Range ^ ": "
                        ^ contentRangeValue total range ^ "\r\n\r\n"
                      end
                    val partHeaders = Array.tabulate (resolvedCount, makeHeader)
                    fun addLengths i acc =
                      if i >= resolvedCount then
                        acc
                      else
                        let
                          val range = Array.sub (resolved, i)
                          val partLength =
                            String.size (Array.sub (partHeaders, i))
                            + (#last range - #first range + 1) + 2
                        in
                          addLengths (i + 1) (acc + partLength)
                        end
                    val bodyLength = String.size ending + addLengths 0 0
                    val bodyArray = Word8Array.array (bodyLength, 0w0)
                    val offset = ref 0
                    fun writeString text =
                      ( Byte.packString
                          (bodyArray, !offset, Substring.full text)
                      ; offset := !offset + String.size text
                      )
                    fun writePart i =
                      if i >= resolvedCount then
                        ()
                      else
                        let
                          val range = Array.sub (resolved, i)
                          val len = #last range - #first range + 1
                        in
                          writeString (Array.sub (partHeaders, i));
                          Word8ArraySlice.copyVec
                            { src =
                                Word8VectorSlice.slice
                                  (body, #first range, SOME len)
                            , dst = bodyArray
                            , di = !offset
                            };
                          offset := !offset + len;
                          writeString "\r\n";
                          writePart (i + 1)
                        end
                    val () = writePart 0
                    val () = writeString ending
                    val multipart =
                      Word8ArraySlice.vector (Word8ArraySlice.full bodyArray)
                    val () = status := 206
                    val () = reason := "Partial Content"
                    val () =
                      HeaderUtils.set Headers.Content_Type
                        ("multipart/byteranges; boundary=" ^ boundary) headers
                    val () = HeaderUtils.remove Headers.Content_Range headers
                    val () =
                      HeaderUtils.set Headers.Content_Length
                        (Int.toString (Word8Vector.length multipart)) headers
                  in
                    multipart
                  end
    end

  structure SendVec =
    SenderFn
      (structure Slice = Word8VectorSliceImpl
       type 'a sock = 'a Transport.sock
       val send = Transport.sendVec
       exception ConnectionClosed = ConnectionClosed)
  structure SendArr =
    SenderFn
      (structure Slice = Word8ArraySliceImpl
       type 'a sock = 'a Transport.sock
       val send = Transport.sendArr
       exception ConnectionClosed = ConnectionClosed)

  fun makeWriter sendVec sendArr method version : response_writer =
    { sendVec = sendVec
    , sendArr = sendArr
    , method = method
    , version = version
    , requestClose = false
    , requestKeepAlive = false
    , preconditions = fn () => true
    , ranges = fn body => body
    , status = ref 200
    , reason = ref "OK"
    , headers = ResponseHeaderDynArray.array (8, (Headers.Other, ""))
    , headersSent = ref false
    , suppressBody = ref false
    , chunked = ref false
    , close = ref false
    , declaredLength = ref NONE
    , bodyBytes = ref 0
    , prepared = ref false
    , finished = ref false
    , aborted = ref false
    }

  val setStatus = ResponseWriter.setStatus
  val addHeader = ResponseWriter.addHeader
  val setHeader = ResponseWriter.setHeader
  val removeHeader = ResponseWriter.removeHeader
  val writeResponseHeaders = ResponseWriter.writeResponseHeaders

  (* Reports whether the response has been committed, that is whether the
     status line and headers have already been written. Middleware can use this
     to avoid writing a fallback response after an inner handler responded. *)
  fun responseSent (writer: response_writer) =
    !(#headersSent writer)

  (* Reports whether [writeResponseBodyVec] or [writeResponseBodyArr]
     drops data for this response. A
     streaming handler can check this after [writeResponseHeaders] and skip
     reading the source when the client will not receive the body.  A response
     that is already prepared or finished also drops further body writes. *)
  fun bodySuppressed (writer: response_writer) =
    !(#suppressBody writer) orelse !(#prepared writer)
    orelse !(#finished writer)
    orelse not (Utils.statusHasBody (!(#status writer)))

  (* Marks a streamed body as incomplete. The connection is closed after the
     response and a chunked response does not get its terminating chunk, so the
     client can tell that the body is truncated. *)
  fun abortResponse (writer: response_writer) =
    (#aborted writer := true; #close writer := true)

  (* Completes a streamed response and reports whether the connection should be
     closed afterwards. *)
  fun finishResponse (writer as {sendVec, ...}: response_writer) =
    if !(#finished writer) then
      !(#close writer)
    else
      let
        val () =
          if !(#headersSent writer) then
            ()
          else
            ( if
                Utils.statusHasBody (!(#status writer))
                andalso
                not (ResponseWriter.hasHeader writer Headers.Content_Length)
                andalso
                not (ResponseWriter.hasHeader writer Headers.Transfer_Encoding)
              then ResponseWriter.setHeader writer Headers.Content_Length "0"
              else ()
            ; ResponseWriter.writeResponseHeaders writer
            )
        val () =
          if
            !(#chunked writer) andalso not (!(#suppressBody writer))
            andalso not (!(#aborted writer))
          then sendVec (Word8VectorSlice.full (Byte.stringToBytes "0\r\n\r\n"))
          else ()
        val () =
          case !(#declaredLength writer) of
            NONE => ()
          | SOME expected =>
              if
                Utils.statusHasBody (!(#status writer))
                andalso not (!(#suppressBody writer))
                andalso not (!(#chunked writer))
                andalso !(#bodyBytes writer) <> expected
              then #close writer := true
              else ()
        val () = #finished writer := true
      in
        !(#close writer)
      end

  structure WriteResponseVec = WriteResponseFn(Word8VectorSliceImpl)
  structure WriteResponseArr = WriteResponseFn(Word8ArraySliceImpl)

  fun makeResponseWriter (state as {socket, ...}: 'a t) (request: request) =
    let
      val method = #method request
      val status = ref 200
      val reason = ref "OK"
      val headers = ResponseHeaderDynArray.array (8, (Headers.Other, ""))
    in
      { sendVec = SendVec.sendAll socket
      , sendArr = SendArr.sendAll socket
      , method = method
      , version = #version request
      , requestClose = headerHasToken state Headers.Connection "close"
      , requestKeepAlive = headerHasToken state Headers.Connection "keep-alive"
      , preconditions = fn () =>
          applyPreconditions state method status reason headers
      , ranges = fn body => applyRanges state status reason headers body
      , status = status
      , reason = reason
      , headers = headers
      , headersSent = ref false
      , suppressBody = ref false
      , chunked = ref false
      , close = ref false
      , declaredLength = ref NONE
      , bodyBytes = ref 0
      , prepared = ref false
      , finished = ref false
      , aborted = ref false
      }
    end

  fun writeResponseBodyVec writer =
    WriteResponseVec.writeResponseBody (#sendVec writer) writer
  fun writeResponseBodyArr writer =
    WriteResponseArr.writeResponseBody (#sendArr writer) writer

  (* Applies the response semantics that need the complete body and then sends
     it.  Streaming handlers should use [writeResponseHeaders] and
     [writeResponseBodyVec] or [writeResponseBodyArr] instead. *)
  fun writeResponse
    (writer as {method, status, preconditions, ranges, ...}: response_writer)
    (body: Word8Vector.vector) =
    if
      !(#finished writer) orelse !(#prepared writer)
      orelse !(#headersSent writer)
    then
      ()
    else
      let
        val () =
          if
            !status = 200
            andalso not (ResponseWriter.hasHeader writer Headers.Accept_Ranges)
          then ResponseWriter.addHeader writer Headers.Accept_Ranges "bytes"
          else ()
        val success = preconditions ()
        val body =
          if !status = 200 then ranges body
          else if success then body
          else Word8Vector.fromList []
        val length = Word8Vector.length body
        val () =
          if
            Utils.statusHasBody (!status)
            andalso not (ResponseWriter.hasHeader writer Headers.Content_Length)
            andalso
            not (ResponseWriter.hasHeader writer Headers.Transfer_Encoding)
          then
            ResponseWriter.setHeader writer Headers.Content_Length
              (Int.toString length)
          else
            ()
        val body =
          if method = Method.HEAD then Word8Vector.fromList [] else body
      in
        #prepared writer := true;
        ResponseWriter.writeResponseHeaders writer;
        if Utils.statusHasBody (!status) then
          WriteResponseVec.writeResponseBodyRaw (#sendVec writer) writer
            (Word8VectorSlice.full body)
        else
          ()
      end

  fun sendError (state: 'a t) status reason =
    let
      val body = Byte.stringToBytes (reason ^ "\n")
      val writer =
        makeWriter (SendVec.sendAll (#socket state))
          (SendArr.sendAll (#socket state)) Method.GET Version.HTTP_1_1
    in
      ResponseWriter.setStatus writer status reason;
      writeResponse writer body
    end
    handle _ => ()

  fun handleConnection (state as {readBuffer, parsePos, ...}: 'a t)
    (handler: handler) =
    let
      fun readRequestLineIO () =
        let
          fun loop () =
            if hasCRLF state then
              let
                val (requestLine, pos) =
                  Parser.requestLine readBuffer (!parsePos)
                val () = parsePos := pos
              in
                requestLine
              end
            else
              let
                val prevLength = !(#readLength state)
                val _ = readChunk state
              in
                if !(#readLength state) = prevLength then raise ConnectionClosed
                else loop ()
              end
        in
          loop ()
        end

      fun loop () =
        let
          val maybeRequest =
            let
              val requestLine = readRequestLineIO ()
              val status = readAllHeaders state
              val () =
                case status of
                  Close => raise ConnectionClosed
                | _ => ()
              val () = ignore (validateHost state (#version requestLine))
              val () =
                if
                  headerCount state Headers.Expect > 0
                  andalso not (expectsContinue state)
                then
                  raise UnsupportedExpectation
                else if
                  expectsContinue state
                then
                  SendVec.sendAll (#socket state)
                    (Word8VectorSlice.full (Byte.stringToBytes
                       "HTTP/1.1 100 Continue\r\n\r\n"))
                else
                  ()
              val headers = materializeHeaders state
              val body = readBody state
            in
              SOME
                { method = #method requestLine
                , target = Span.toString readBuffer (#target requestLine)
                , version = #version requestLine
                , headers = headers
                , body = body
                }
            end
            handle
              ConnectionClosed => NONE
            | BadRequest _ => (sendError state 400 "Bad Request"; NONE)
            | UnsupportedExpectation =>
                (sendError state 417 "Expectation Failed"; NONE)
            | Parser.Error _ => (sendError state 400 "Bad Request"; NONE)
        in
          case maybeRequest of
            NONE => ()
          | SOME request =>
              let
                val writer = makeResponseWriter state request
                val () =
                  handler request writer
                  handle _ =>
                    if !(#headersSent writer) then
                      (#aborted writer := true; #close writer := true)
                    else
                      ( ResponseWriter.setStatus writer 500
                          "Internal Server Error"
                      ; ResponseWriter.clearHeaders writer
                      ; writeResponse writer
                          (Byte.stringToBytes "Internal error\n")
                      )
                val close = finishResponse writer
              in
                if close then () else (reset state; loop ())
              end
        end
    in
      loop ()
    end

  (* --------------------------------------------------------------------- *)
  (* Router dispatch.                                                       *)
  (* --------------------------------------------------------------------- *)

  val routerMethods = Array.fromList
    [ Method.GET
    , Method.HEAD
    , Method.POST
    , Method.PUT
    , Method.DELETE
    , Method.CONNECT
    , Method.OPTIONS
    , Method.TRACE
    , Method.PATCH
    ]

  fun methodName Method.GET = "GET"
    | methodName Method.HEAD = "HEAD"
    | methodName Method.POST = "POST"
    | methodName Method.PUT = "PUT"
    | methodName Method.DELETE = "DELETE"
    | methodName Method.CONNECT = "CONNECT"
    | methodName Method.OPTIONS = "OPTIONS"
    | methodName Method.TRACE = "TRACE"
    | methodName Method.PATCH = "PATCH"

  (* Builds the Allow header for a 405 response.  An implicit HEAD is allowed
     whenever GET is, matching the retry performed by [routeRequest]. *)
  fun allowedValue (router: (request, response_writer -> unit) Router.t) target =
    let
      val buffer = CharArray.array (64, #"\000")
      val length = ref 0
      val getAllowed = ref false
      fun append s =
        let
          val n = String.size s
          fun loop i =
            if i >= n then
              ()
            else
              ( CharArray.update (buffer, !length + i, String.sub (s, i))
              ; loop (i + 1)
              )
        in
          loop 0;
          length := !length + n
        end
      fun found method =
        case Router.find router method target of
          Router.Found _ => true
        | _ => false
      fun allowed method =
        if method = Method.HEAD then !getAllowed orelse found Method.HEAD
        else found method
      fun loop i =
        if i >= Array.length routerMethods then
          ()
        else
          let
            val method = Array.sub (routerMethods, i)
            val ok = allowed method
            val () = if method = Method.GET then getAllowed := ok else ()
            val () =
              if ok then
                ( if !length > 0 then append ", " else ()
                ; append (methodName method)
                )
              else
                ()
          in
            loop (i + 1)
          end
    in
      loop 0;
      String.substring (CharArray.vector buffer, 0, !length)
    end

  fun matchedPath match =
    case match of
      Router.MethodNotAllowed => true
    | _ => false

  fun routeRequest (router: (request, response_writer -> unit) Router.t)
    (req: request) (writer: response_writer) =
    let
      val target = #target req
      fun dispatch method =
        Router.find router method target
      fun missing matched =
        if matched then
          ( ResponseWriter.setStatus writer 405 "Method Not Allowed"
          ; ResponseWriter.setHeader writer Headers.Allow
              (allowedValue router target)
          ; writeResponse writer methodNotAllowedBody
          )
        else
          ( ResponseWriter.setStatus writer 404 "Not Found"
          ; writeResponse writer notFoundBody
          )
    in
      case dispatch (#method req) of
        Router.Found (handler, context) => handler req context writer
      | result =>
          if #method req = Method.HEAD then
            (case dispatch Method.GET of
               Router.Found (handler, context) => handler req context writer
             | getResult =>
                 missing (matchedPath result orelse matchedPath getResult))
          else
            missing (matchedPath result)
    end

  fun handleConnectionRouter state router =
    handleConnection state (routeRequest router)

  fun applyMiddlewares middlewares handler =
    List.foldr (fn (middleware, next) => middleware next) handler middlewares

  fun routeRequestWith middleware router request =
    middleware (routeRequest router) request

  fun handleConnectionWith state middleware handler =
    handleConnection state (middleware handler)

  fun handleConnectionRouterWith state middleware router =
    handleConnection state (routeRequestWith middleware router)
end

functor ToOutstreamFn(Structs: TO_OUTSTREAM_STRUCTS): TO_OUTSTREAM =
struct
  open Structs

  fun toOutstream chunkSize (responseWriter: Server.response_writer) :
    BinIO.outstream =
    let
      val writeVec = fn slice =>
        ( Server.writeResponseBodyVec responseWriter slice
        ; Word8VectorSlice.length slice
        )
      val writeArr = fn slice =>
        ( Server.writeResponseBodyArr responseWriter slice
        ; Word8ArraySlice.length slice
        )
      val writer = BinPrimIO.WR
        { name = "response_writer_outstream"
        , chunkSize = chunkSize
        , writeVec = SOME writeVec
        , writeArr = SOME writeArr
        , writeVecNB = NONE
        , writeArrNB = NONE
        , block = NONE
        , canOutput = NONE
        , getPos = NONE
        , setPos = NONE
        , endPos = NONE
        , verifyPos = NONE
        , close = fn () => ignore (Server.finishResponse responseWriter)
        , ioDesc = NONE
        }
      val streamOut = BinIO.StreamIO.mkOutstream (writer, IO.NO_BUF)
    in
      BinIO.mkOutstream streamOut
    end
end

(* Compatibility wrapper for the ordinary socket case. *)
functor ServerFn(Socket: SOCKET) =
struct
  structure Transport =
  struct
    type 'a sock = ('a, Socket.active Socket.stream) Socket.sock

    fun recvArr (socket, slice) = Socket.recvArr (socket, slice)
    fun sendVec (socket, slice) = Socket.sendVec (socket, slice)
    fun sendArr (socket, slice) = Socket.sendArr (socket, slice)
    fun close socket = Socket.close socket
  end

  structure Server = TransportServerFn(Transport)
  open Server
end

structure SocketTransport =
struct
  type 'a sock = ('a, Socket.active Socket.stream) Socket.sock

  fun recvArr (socket, slice) = Socket.recvArr (socket, slice)
  fun sendVec (socket, slice) = Socket.sendVec (socket, slice)
  fun close socket = Socket.close socket
end
