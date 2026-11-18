structure HeaderArray =
  MonoArrayFn(type elem = {header: Headers.t, value: Span.t})
structure HeaderDynarray = DynamicArrayFn(HeaderArray)

structure ResponseHeaderArray = MonoArrayFn(type elem = string * string)
structure ResponseHeaderDynArray = DynamicArrayFn(ResponseHeaderArray)

signature TRANSPORT =
sig
  type 'a sock

  val recvArr: 'a sock * Word8ArraySlice.slice -> int
  val sendVec: 'a sock * Word8VectorSlice.slice -> int
  val close: 'a sock -> unit
end

functor TransportServerFn(Transport: TRANSPORT) :>
  SERVER
  where type 'a sock = 'a Transport.sock =
struct
  type 'a sock = 'a Transport.sock

  val chunkSize = 1024
  val bufferSize = chunkSize * 4

  val cr = 0w13
  val lf = 0w10
  val comma = 0w44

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

  type response =
    { status: int
    , reason: string
    , headers: ResponseHeaderDynArray.array
    , body: Word8Vector.vector
    }

  type request =
    { method: Method.t
    , target: string
    , version: Version.t
    , headers: (string * string) array
    , body: Word8Vector.vector
    }

  type middleware = (request -> response) -> request -> response

  fun init (socket: 'a Transport.sock) : 'a t =
    { socket = socket
    , readBuffer = Unsafe.Word8Array.create bufferSize
    , writeBuffer = Unsafe.Word8Array.create bufferSize
    , headers = HeaderDynarray.array
        (32, {header = Headers.Other, value = {len = 0, offset = 0}})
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

  fun headerCount ({headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i acc =
        if i > bound then
          acc
        else
          let val {header, value = _} = HeaderDynarray.sub (headers, i)
          in loop (i + 1) (if header = name then acc + 1 else acc)
          end
    in
      loop 0 0
    end

  fun getHeader (state as {headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i =
        if i > bound then
          NONE
        else
          let val {header, value} = HeaderDynarray.sub (headers, i)
          in if header = name then SOME value else loop (i + 1)
          end
    in
      loop 0
    end

  fun getHeaderString (state as {readBuffer, ...}: 'a t) name =
    Option.map (Span.toString readBuffer) (getHeader state name)

  fun wireHeaderName header =
    String.map (fn #"_" => #"-" | ch => Char.toLower ch) (Headers.show header)

  fun materializeHeaders ({readBuffer, headers, ...}: 'a t) =
    let
      val bound = HeaderDynarray.bound headers
    in
      Array.tabulate (bound + 1, fn i =>
        let val {header, value} = HeaderDynarray.sub (headers, i)
        in (wireHeaderName header, Span.toString readBuffer value)
        end)
    end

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

  fun headerHasToken ({readBuffer, headers, ...}: 'a t) name token =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          let
            val {header, value} = HeaderDynarray.sub (headers, i)
          in
            if
              header = name
              andalso
              List.exists (fn part => normalize part = token)
                (String.fields (fn ch => ch = #",")
                   (Span.toString readBuffer value))
            then true
            else loop (i + 1)
          end
    in
      loop 0
    end

  fun getHeaders (state as {headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i acc =
        if i < 0 then
          acc
        else
          let val {header, value} = HeaderDynarray.sub (headers, i)
          in loop (i - 1) (if header = name then value :: acc else acc)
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

  fun ifMatchConditionSatisfied readBuffer resource condition tags tagCount =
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

  fun ifNoneMatchConditionSatisfied readBuffer resource condition tags tagCount =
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
      val size = trim (Substring.string size)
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

  fun readContentLength (state as {readBuffer, ...}: 'a t) body span =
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


  fun httpDate () =
    Date.fmt "%a, %d %b %Y %H:%M:%S GMT" (Date.fromTimeUniv (Time.now ()))

  fun headerNameEquals name (headerName, _) =
    String.map Char.toLower headerName = String.map Char.toLower name

  fun responseHasHeader name ({headers, ...}: response) =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          headerNameEquals name (ResponseHeaderDynArray.sub (headers, i))
          orelse loop (i + 1)
    in
      loop 0
    end

  fun addResponseHeader name value (response as {headers, ...}: response) =
    if responseHasHeader name response then
      response
    else
      ( ResponseHeaderDynArray.update
          (headers, ResponseHeaderDynArray.bound headers + 1, (name, value))
      ; response
      )

  fun responseHasToken ({headers, ...}: response) name token =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          let
            val (headerName, value) = ResponseHeaderDynArray.sub (headers, i)
          in
            (String.map Char.toLower headerName = String.map Char.toLower name
             andalso
             List.exists (fn part => normalize part = token)
               (String.fields (fn ch => ch = #",") value)) orelse loop (i + 1)
          end
    in
      loop 0
    end

  fun responseHeader name ({headers, ...}: response) =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          NONE
        else
          let
            val (headerName, value) = ResponseHeaderDynArray.sub (headers, i)
            val entry = (headerName, value)
          in
            if headerNameEquals name entry then SOME value else loop (i + 1)
          end
    in
      loop 0
    end

  fun responseBody ({body, ...}: response) = body

  fun responseStatus ({status, ...}: response) = status

  fun setResponseHeader name value
    (response as {status, reason, headers, body}: response) =
    let
      val bound = ResponseHeaderDynArray.bound headers
      val newHeaders = ResponseHeaderDynArray.array (bound + 2, ("", ""))
      val index = ref 0
      val inserted = ref false
      fun append header =
        ( ResponseHeaderDynArray.update (newHeaders, !index, header)
        ; index := !index + 1
        )
      fun loop i =
        if i > bound then
          ()
        else
          let
            val (headerName, headerValue) =
              ResponseHeaderDynArray.sub (headers, i)
            val entry = (headerName, headerValue)
          in
            ( if headerNameEquals name entry then
                if !inserted then ()
                else (append (name, value); inserted := true)
              else
                append entry
            ; loop (i + 1)
            )
          end
      val () = loop 0
      val () = if !inserted then () else append (name, value)
    in
      {status = status, reason = reason, headers = newHeaders, body = body}
    end

  fun removeResponseHeader name
    (response as {status, reason, headers, body}: response) =
    let
      val bound = ResponseHeaderDynArray.bound headers
      val newHeaders = ResponseHeaderDynArray.array (bound + 1, ("", ""))
      val index = ref 0
      fun loop i =
        if i > bound then
          ()
        else
          let
            val (headerName, headerValue) =
              ResponseHeaderDynArray.sub (headers, i)
            val entry = (headerName, headerValue)
          in
            if headerNameEquals name entry then
              ()
            else
              ( ResponseHeaderDynArray.update (newHeaders, !index, entry)
              ; index := !index + 1
              );
            loop (i + 1)
          end
      val () = loop 0
    in
      {status = status, reason = reason, headers = newHeaders, body = body}
    end

  fun withBody body ({status, reason, headers, ...}: response) =
    {status = status, reason = reason, headers = headers, body = body}

  fun setResponseStatus status reason ({headers, body, ...}: response) =
    {status = status, reason = reason, headers = headers, body = body}

  fun parseResponseValue parser value =
    let
      val len = String.size value
      val buffer = Word8Array.array (len, 0w0)
      val () = Byte.packString (buffer, 0, Substring.full value)
    in
      parser buffer {offset = 0, len = len}
    end

  fun responseDate name response =
    case responseHeader name response of
      NONE => NONE
    | SOME value =>
        (SOME
           (parseResponseValue (fn buffer => #1 o Parser.parseDate buffer) value))
        handle Parser.Error _ => NONE

  fun responseEntityTag response =
    case responseHeader "ETag" response of
      NONE => NONE
    | SOME value =>
        (SOME
           (parseResponseValue
              (fn buffer =>
                 fn span => let val (weak, tag) = Parser.parseETag buffer span
                            in {weak = weak, tag = Span.toString buffer tag}
                            end) value))
        handle Parser.Error _ => NONE

  fun applyPreconditions state method response =
    if #status response <> 200 then
      response
    else
      let
        val etag = responseEntityTag response
        val lastModified = responseDate "Last-Modified" response
        val hasValidators = Option.isSome etag orelse Option.isSome lastModified
      in
        if not hasValidators then
          response
        else
          case
            evaluatePreconditions state
              {etag = etag, lastModified = lastModified}
          of
            Proceed => response
          | NotModified =>
              if method = Method.GET orelse method = Method.HEAD then
                let
                  val response = setResponseStatus 304 "Not Modified" response
                  val response = withBody emptyBody response
                  val response = removeResponseHeader "Content-Length" response
                  val response = removeResponseHeader "Content-Type" response
                in
                  response
                end
              else
                let
                  val response =
                    setResponseStatus 412 "Precondition Failed" response
                  val response = withBody emptyBody response
                  val response = removeResponseHeader "Content-Length" response
                  val response = removeResponseHeader "Content-Range" response
                in
                  response
                end
          | PreconditionFailed =>
              let
                val response =
                  setResponseStatus 412 "Precondition Failed" response
                val response = withBody emptyBody response
                val response = removeResponseHeader "Content-Length" response
                val response = removeResponseHeader "Content-Range" response
              in
                response
              end
      end

  fun ifRangeAllows state response =
    case getIfRange state of
      NONE => true
    | SOME (Parser.IfRangeETag (weak, tag)) =>
        (case responseEntityTag response of
           NONE => false
         | SOME current =>
             not weak andalso not (#weak current) andalso #tag current = tag)
    | SOME (Parser.IfRangeDate date) =>
        (case responseDate "Last-Modified" response of
           NONE => false
         | SOME modified => not (dateAfter modified date))

  fun contentRangeValue total {first, last} =
    "bytes " ^ Int.toString first ^ "-" ^ Int.toString last ^ "/"
    ^ Int.toString total

  fun applyRangeResponse state response =
    let
      val total = Word8Vector.length (#body response)
    in
      if #status response <> 200 orelse total = 0 then
        response
      else
        case getRangeArray state of
          NONE => response
        | SOME (ranges, rangeCount) =>
            if not (ifRangeAllows state response) then
              response
            else
              case resolveRangeArray total ranges rangeCount of
                NoRangeArray => response
              | UnsatisfiableRangeArray =>
                  let
                    val response =
                      setResponseStatus 416 "Range Not Satisfiable" response
                    val response =
                      setResponseHeader "Content-Range"
                        ("bytes */" ^ Int.toString total) response
                    val response = withBody emptyBody response
                    val response =
                      removeResponseHeader "Content-Length" response
                  in
                    response
                  end
              | RangeArray (resolved, 1) =>
                  let
                    val range = Array.sub (resolved, 0)
                    val part = sliceBody (#body response) range
                    val response =
                      setResponseStatus 206 "Partial Content" response
                    val response =
                      setResponseHeader "Content-Range"
                        (contentRangeValue total range) response
                    val response =
                      setResponseHeader "Content-Length"
                        (Int.toString (Word8Vector.length part)) response
                    val response = withBody part response
                  in
                    response
                  end
              | RangeArray (resolved, resolvedCount) =>
                  let
                    val boundary = "mlhttp-byteranges-boundary"
                    val contentType =
                      case responseHeader "Content-Type" response of
                        SOME value => value
                      | NONE => "application/octet-stream"
                    val ending = "--" ^ boundary ^ "--\r\n"
                    fun makeHeader i =
                      let
                        val range = Array.sub (resolved, i)
                      in
                        "--" ^ boundary ^ "\r\nContent-Type: " ^ contentType
                        ^ "\r\nContent-Range: " ^ contentRangeValue total range
                        ^ "\r\n\r\n"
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
                                  (#body response, #first range, SOME len)
                            , dst = bodyArray
                            , di = !offset
                            };
                          offset := !offset + len;
                          writeString "\r\n";
                          writePart (i + 1)
                        end
                    val () = writePart 0
                    val () = writeString ending
                    val body =
                      Word8ArraySlice.vector (Word8ArraySlice.full bodyArray)
                    val response =
                      setResponseStatus 206 "Partial Content" response
                    val response =
                      setResponseHeader "Content-Type"
                        ("multipart/byteranges; boundary=" ^ boundary) response
                    val response = removeResponseHeader "Content-Range" response
                    val response =
                      setResponseHeader "Content-Length"
                        (Int.toString (Word8Vector.length body)) response
                    val response = withBody body response
                  in
                    response
                  end
    end

  fun applyResponseSemantics state method response =
    applyRangeResponse state (applyPreconditions state method response)

  fun suppressBodyForHead method response =
    if
      method = Method.HEAD andalso #status response <> 204
      andalso #status response <> 304
    then
      let
        val length = Word8Vector.length (#body response)
        val response =
          setResponseHeader "Content-Length" (Int.toString length) response
      in
        withBody emptyBody response
      end
    else
      response

  fun sendAll socket slice =
    let
      fun loop slice =
        if Word8VectorSlice.length slice = 0 then
          ()
        else
          let
            val sent = Transport.sendVec (socket, slice)
          in
            if sent <= 0 then raise ConnectionClosed
            else loop (Word8VectorSlice.subslice (slice, sent, NONE))
          end
    in
      loop slice
    end

  fun sendResponse (state as {socket, ...}: 'a t) (response: response) =
    let
      val {status, reason, headers, body} = response
      val hasBody =
        status <> 204 andalso status <> 304
        andalso not (status >= 100 andalso status < 200)
      val () =
        if responseHasHeader "Date" response then
          ()
        else
          ResponseHeaderDynArray.update
            ( headers
            , ResponseHeaderDynArray.bound headers + 1
            , ("Date", httpDate ())
            )
      val () =
        if not hasBody orelse responseHasHeader "Content-Length" response then
          ()
        else
          ResponseHeaderDynArray.update
            ( headers
            , ResponseHeaderDynArray.bound headers + 1
            , ("Content-Length", Int.toString (Word8Vector.length body))
            )
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          ()
        else
          let
            val (name, value) = ResponseHeaderDynArray.sub (headers, i)
          in
            sendAll socket (Word8VectorSlice.full (Byte.stringToBytes
              (name ^ ": " ^ value ^ "\r\n")));
            loop (i + 1)
          end
    in
      sendAll socket (Word8VectorSlice.full (Byte.stringToBytes
        ("HTTP/1.1 " ^ Int.toString status ^ " " ^ reason ^ "\r\n")));
      loop 0;
      sendAll socket (Word8VectorSlice.full (Byte.stringToBytes "\r\n"));
      if hasBody then sendAll socket (Word8VectorSlice.full body) else ()
    end

  fun makeResponse status reason body : response =
    { status = status
    , reason = reason
    , headers = ResponseHeaderDynArray.array (8, ("", ""))
    , body = body
    }

  fun response200 body =
    makeResponse 200 "OK" body
  fun response201 body =
    makeResponse 201 "Created" body
  fun response204 () =
    makeResponse 204 "No Content" emptyBody
  fun response206 body =
    makeResponse 206 "Partial Content" body
  fun response301 body =
    makeResponse 301 "Moved Permanently" body
  fun response302 body =
    makeResponse 302 "Found" body
  fun response304 () =
    makeResponse 304 "Not Modified" emptyBody
  fun response400 body =
    makeResponse 400 "Bad Request" body
  fun response401 body =
    makeResponse 401 "Unauthorized" body
  fun response403 body =
    makeResponse 403 "Forbidden" body
  fun response404 body =
    makeResponse 404 "Not Found" body
  fun response405 body =
    makeResponse 405 "Method Not Allowed" body
  fun response408 body =
    makeResponse 408 "Request Timeout" body
  fun response411 body =
    makeResponse 411 "Length Required" body
  fun response412 body =
    makeResponse 412 "Precondition Failed" body
  fun response413 body =
    makeResponse 413 "Payload Too Large" body
  fun response414 body =
    makeResponse 414 "URI Too Long" body
  fun response416 body =
    makeResponse 416 "Range Not Satisfiable" body
  fun response417 body =
    makeResponse 417 "Expectation Failed" body
  fun response500 body =
    makeResponse 500 "Internal Server Error" body
  fun response501 body =
    makeResponse 501 "Not Implemented" body
  fun response503 body =
    makeResponse 503 "Service Unavailable" body
  fun response505 body =
    makeResponse 505 "HTTP Version Not Supported" body

  fun shouldClose (state: 'a t) version (response: response) =
    let
      val requestClose = headerHasToken state Headers.Connection "close"
      val requestKeepAlive =
        headerHasToken state Headers.Connection "keep-alive"
      val responseClose = responseHasToken response "Connection" "close"
      val responseKeepAlive =
        responseHasToken response "Connection" "keep-alive"
    in
      if responseClose then
        true
      else
        case version of
          Version.HTTP_1_0 => not (requestKeepAlive orelse responseKeepAlive)
        | Version.HTTP_1_1 => requestClose
    end

  fun sendError state status reason =
    let val body = Byte.stringToBytes (reason ^ "\n")
    in sendResponse state (makeResponse status reason body) handle _ => ()
    end

  fun handleConnection (state as {readBuffer, parsePos, ...}: 'a t)
    (handler: request -> response) =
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
                  sendAll (#socket state)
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
                val response =
                  handler request
                  handle _ =>
                    response500 (Byte.stringToBytes "Internal error\n")
                val response =
                  if #status response = 200 then
                    addResponseHeader "Accept-Ranges" "bytes" response
                  else
                    response
                val response =
                  applyResponseSemantics state (#method request) response
                val response = suppressBodyForHead (#method request) response
                val close = shouldClose state (#version request) response
                val response =
                  if close then
                    addResponseHeader "Connection" "close" response
                  else
                    case #version request of
                      Version.HTTP_1_0 =>
                        addResponseHeader "Connection" "keep-alive" response
                    | Version.HTTP_1_1 => response
                val () = sendResponse state response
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
  fun allowedValue (router: (request, response) Router.t) target =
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

  fun routeRequest (router: (request, response) Router.t) (req: request) :
    response =
    let
      val target = #target req
      fun dispatch method =
        Router.find router method target
      fun missing matched =
        if matched then
          addResponseHeader "Allow" (allowedValue router target)
            (response405 methodNotAllowedBody)
        else
          response404 notFoundBody
    in
      case dispatch (#method req) of
        Router.Found (handler, context) => handler req context
      | result =>
          if #method req = Method.HEAD then
            (case dispatch Method.GET of
               Router.Found (handler, context) => handler req context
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

(* Compatibility wrapper for the ordinary socket case. *)
functor ServerFn(Socket: SOCKET) =
struct
  structure Transport =
  struct
    type 'a sock = ('a, Socket.active Socket.stream) Socket.sock

    fun recvArr (socket, slice) = Socket.recvArr (socket, slice)
    fun sendVec (socket, slice) = Socket.sendVec (socket, slice)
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
