structure UnitTest = UnitTestFn(Generic)
open UnitTest
structure Server = ServerFn(Socket)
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

  (* Runs [handler] against an in-memory writer and returns the serialized
     response. *)
  fun capture method version handler =
    let
      val chunks = ref []
      val writer =
        Server.makeWriter
          (fn slice => chunks := Word8VectorSlice.vector slice :: !chunks)
          method version
    in
      handler writer;
      Byte.bytesToString (Word8Vector.concat (List.rev (!chunks)))
    end

  fun captureResponse method version handler =
    parse (capture method version handler)
(*#showBasis "tests_123.basis"*)
end
