structure UnitTest = UnitTestFn(Generic)
open UnitTest
structure Server = ServerFn(Socket)
structure ToOutstream = ToOutstreamFn(struct
  structure BinPrimIO = BinPrimIO
  structure BinIO = BinIO
  structure Server = Server
end)
structure TLS = TlsFn(OpenSSL)

(* Helpers for tests that drive a response writer directly instead of going
   through a socket. *)
structure TestHttp =
struct
  type response =
    {status: int, reason: string, headers: (string * string) list, body: string}

  fun find needle haystack =
    let
      val needleSize = String.size needle
      val haystackSize = String.size haystack
      fun loop i =
        if i + needleSize > haystackSize then NONE
        else if String.substring (haystack, i, needleSize) = needle then SOME i
        else loop (i + 1)
    in
      loop 0
    end

  fun splitOn separator text =
    let
      val size = String.size text
      fun loop (start, acc) =
        case find separator (String.substring (text, start, size - start)) of
          NONE => List.rev (String.substring (text, start, size - start) :: acc)
        | SOME offset =>
            let
              val index = start + offset
            in
              loop
                ( index + String.size separator
                , String.substring (text, start, index - start) :: acc
                )
            end
    in
      loop (0, [])
    end

  fun parseStatusLine line =
    case splitOn " " line of
      protocol :: status :: reason =>
        { status =
            (case Int.fromString status of
               SOME status => status
             | NONE => 0)
        , reason = String.concatWith " " reason
        }
    | _ => {status = 0, reason = ""}

  fun parseHeader line =
    case splitOn ":" line of
      name :: value => (name, String.concatWith ":" value)
    | _ => (line, "")

  fun parse raw =
    case find "\r\n\r\n" raw of
      NONE => {status = 0, reason = "", headers = [], body = raw}
    | SOME index =>
        let
          val head = String.substring (raw, 0, index)
          val body = String.substring
            (raw, index + 4, String.size raw - index - 4)
          val lines = splitOn "\r\n" head
          val statusLine =
            case lines of
              line :: _ => parseStatusLine line
            | [] => {status = 0, reason = ""}
          val headerLines =
            case lines of
              _ :: rest => rest
            | [] => []
        in
          { status = #status statusLine
          , reason = #reason statusLine
          , headers = List.map parseHeader headerLines
          , body = body
          }
        end

  fun header name ({headers, ...}: response) =
    let
      val lower = String.map Char.toLower name
      fun loop lines =
        case lines of
          [] => NONE
        | (headerName, value) :: rest =>
            if String.map Char.toLower headerName = lower then
              SOME
                (if String.isPrefix " " value then
                   String.substring (value, 1, String.size value - 1)
                 else
                   value)
            else
              loop rest
    in
      loop headers
    end

  fun dechunk text =
    let
      val total = String.size text
      fun findCRLF start =
        case find "\r\n" (String.substring (text, start, total - start)) of
          NONE => NONE
        | SOME offset => SOME (start + offset)
      fun trimSize line =
        let
          val sizePart =
            case splitOn ";" line of
              part :: _ => part
            | [] => line
          val sizePart = Substring.dropl Char.isSpace (Substring.full sizePart)
          val sizePart = Substring.dropr Char.isSpace sizePart
        in
          Substring.string sizePart
        end
      fun parseSize line =
        case
          Int.scan StringCvt.HEX Substring.getc (Substring.full (trimSize line))
        of
          SOME (size, rest) => if Substring.isEmpty rest then size else 0
        | NONE => 0
      fun loop start acc =
        case findCRLF start of
          NONE => String.concat (List.rev acc)
        | SOME lineEnd =>
            let
              val line = String.substring (text, start, lineEnd - start)
              val size = parseSize line
            in
              if size <= 0 then
                String.concat (List.rev acc)
              else
                let
                  val dataStart = lineEnd + 2
                  val dataEnd = dataStart + size
                in
                  if dataEnd + 2 > total then
                    String.concat (List.rev acc)
                  else
                    loop (dataEnd + 2)
                      (String.substring (text, dataStart, size) :: acc)
                end
            end
    in
      loop 0 []
    end

  fun containsToken token value =
    Option.isSome (find token (String.map Char.toLower value))

  (* Runs [handler] against an in-memory writer, finishes the response just as
     [handleConnection] does, and returns the serialized bytes. *)
  fun capture method version handler =
    let
      val chunks = ref []
      val writer =
        Server.makeWriter
          (fn slice => chunks := Word8VectorSlice.vector slice :: !chunks)
          (fn slice => chunks := Word8ArraySlice.vector slice :: !chunks) method
          version
    in
      handler writer;
      ignore (Server.finishResponse writer);
      Byte.bytesToString (Word8Vector.concat (List.rev (!chunks)))
    end

  fun captureResponse method version handler =
    let
      val response = parse (capture method version handler)
    in
      case header "Transfer-Encoding" response of
        SOME value =>
          if containsToken "chunked" value then
            { status = #status response
            , reason = #reason response
            , headers = #headers response
            , body = dechunk (#body response)
            }
          else
            response
      | NONE => response
    end
end
