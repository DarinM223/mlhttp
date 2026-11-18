(* Static-file middleware.

   The middleware only handles GET and HEAD requests whose target maps to a
   regular file below the configured root.  Everything else is passed to the
   next handler.  Paths are decoded exactly once, split on '/', and rejected
   if they contain dot segments, encoded separators, NUL bytes, control
   characters, or hidden files.  Symlinks are resolved before opening a file
   and must still point inside the root. *)
functor StaticFn(Server: SERVER) :> STATIC
                                    where type request = Server.request
                                    and type response = Server.response =
struct
  type request = Server.request
  type response = Server.response
  type middleware = (request -> response) -> request -> response

  (* Raised for a target that attempts to leave the root directory or access
     a hidden file. *)
  exception UnsafePath

  (* Raised for a malformed percent escape. *)
  exception MalformedPath

  val forbiddenBody = Byte.stringToBytes "Forbidden\n"
  val badRequestBody = Byte.stringToBytes "Bad Request\n"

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

  (* Decode one path segment.  Encoded '/' and '\\' are rejected instead of
     being turned into separators.  This keeps the segment structure that was
     validated intact. *)
  fun decodeSegment raw =
    let
      val length = String.size raw
      val output = CharArray.array (length, #"\000")
      fun loop (i, out) =
        if i >= length then
          String.substring (CharArray.vector output, 0, out)
        else
          case String.sub (raw, i) of
            #"%" =>
              if i + 2 >= length then
                raise MalformedPath
              else
                let
                  val high = hexValue (String.sub (raw, i + 1))
                  val low = hexValue (String.sub (raw, i + 2))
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
                        ( CharArray.update (output, out, Char.chr byte)
                        ; loop (i + 3, out + 1)
                        )
                    end
                end
          | #"/" => raise UnsafePath
          | #"\\" => raise UnsafePath
          | ch =>
              let
                val code = Char.ord ch
              in
                if code < 32 orelse code = 127 then raise UnsafePath
                else (CharArray.update (output, out, ch); loop (i + 1, out + 1))
              end
    in
      loop (0, 0)
    end

  fun pathSegments path =
    let
      fun check raw =
        let
          val segment = decodeSegment raw
        in
          if segment = "." orelse segment = ".." then
            raise UnsafePath
          else if String.size segment > 0 andalso String.sub (segment, 0) = #"." then
            raise UnsafePath
          else
            segment
        end
    in
      List.map check (String.fields (fn ch => ch = #"/") path)
    end

  (* Strip the query string.  Only origin-form targets are handled. *)
  fun targetPath target =
    let
      val length = String.size target
      fun loop i =
        if i >= length then
          target
        else
          case String.sub (target, i) of
            #"?" => String.substring (target, 0, i)
          | #"#" => raise MalformedPath
          | _ => loop (i + 1)
      val path = loop 0
    in
      if path = "" orelse String.sub (path, 0) <> #"/" then NONE else SOME path
    end

  datatype target_result = Target of string | Skip | BadTarget

  fun classifyTarget target =
    (case targetPath target of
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

  fun joinSegments segments =
    case segments of
      [] => ""
    | first :: rest =>
        List.foldl (fn (segment, path) => OS.Path.concat (path, segment)) first
          rest

  fun resolveFile root segments =
    let
      val relative = joinSegments segments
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
                            if Posix.FileSys.ST.isReg indexInfo then SOME index
                            else NONE
                        | NONE => NONE)
                 end
               else if Posix.FileSys.ST.isReg info andalso relative <> "" then
                 SOME canonical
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

  fun responseForFile file body =
    let
      val response = Server.response200 body
      val response =
        Server.setResponseHeader "Content-Type" (contentType file) response
      val response =
        Server.setResponseHeader "X-Content-Type-Options" "nosniff" response
      val response =
        (Server.setResponseHeader "Last-Modified"
           (httpDate (OS.FileSys.modTime file)) response)
        handle _ => response
    in
      response
    end

  (* Returns [NONE] when the request does not name a regular file below the
     root.  Unsafe and malformed targets get a response so they never fall
     through to an application handler. *)
  fun tryServe root path =
    (case resolveFile root (pathSegments path) of
       NONE => NONE
     | SOME file =>
         (case readFileAttempt file of
            NONE => NONE
          | SOME body => SOME (responseForFile file body)))
    handle
      UnsafePath => SOME (Server.response403 forbiddenBody)
    | MalformedPath => SOME (Server.response400 badRequestBody)

  fun middleware rootPath =
    let
      val root = canonicalRoot rootPath
      fun dispatch (next: request -> response) (request: request) =
        if #method request <> Method.GET andalso #method request <> Method.HEAD then
          next request
        else
          case classifyTarget (#target request) of
            Skip => next request
          | BadTarget => Server.response400 badRequestBody
          | Target path =>
              (case tryServe root path of
                 NONE => next request
               | SOME response => response)
    in
      dispatch
    end

  val serve = middleware
end
