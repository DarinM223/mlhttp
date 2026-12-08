open Generic UnitTest

structure Static =
  StaticFn
    (structure Server = Server structure BinIO = BinIO structure Posix = Posix)

(* -------------------------------------------------------------------------- *)
(* Test fixture                                                               *)
(* -------------------------------------------------------------------------- *)

fun makeDir path = OS.FileSys.mkDir path
fun writeText path text =
  let val stream = TextIO.openOut path
  in TextIO.output (stream, text); TextIO.closeOut stream
  end

fun writeRepeated path ch count =
  let
    val stream = TextIO.openOut path
    val chunk = String.implode (List.tabulate (1000, fn _ => ch))
    fun loop remaining =
      if remaining <= 0 then
        ()
      else
        ( TextIO.output (stream, String.extract (chunk, 0, SOME
            (Int.min (remaining, 1000))))
        ; loop (remaining - 1000)
        )
  in
    loop count;
    TextIO.closeOut stream
  end

val base = OS.FileSys.tmpName ()
val () = OS.FileSys.remove base handle _ => ()
val () = makeDir base

val root = OS.Path.concat (base, "root")
val outside = OS.Path.concat (base, "outside")
val sibling = OS.Path.concat (base, "root2")

val () = makeDir root
val () = makeDir outside
val () = makeDir sibling

val () = writeText (OS.Path.concat (root, "hello.txt")) "hello world\n"
val () = writeText (OS.Path.concat (root, "index.html")) "<h1>home</h1>\n"
val () = writeText (OS.Path.concat (root, "data.json")) "{\"ok\":true}\n"
val () = writeText (OS.Path.concat (root, "script.js")) "console.log(1);\n"
val () = writeText (OS.Path.concat (root, "noext")) "raw\n"
val () = writeText (OS.Path.concat (root, ".secret")) "hidden\n"
val () = writeText (OS.Path.concat (root, "space name.txt")) "spaced\n"
val largeSize = 200000
val () = writeRepeated (OS.Path.concat (root, "large.bin")) #"x" largeSize
val growPath = OS.Path.concat (root, "grow.bin")
val shrinkPath = OS.Path.concat (root, "shrink.bin")
val growSize = 100
val shrinkSize = 200000
val () = writeRepeated growPath #"g" growSize
val () = writeRepeated shrinkPath #"s" shrinkSize
val () = writeText (OS.Path.concat (root, "empty.bin")) ""
val () = writeText (OS.Path.concat (outside, "secret.txt")) "TOP SECRET\n"
val () = writeText (OS.Path.concat (sibling, "secret.txt")) "SIBLING SECRET\n"

val sub = OS.Path.concat (root, "sub")
val noindex = OS.Path.concat (root, "noindex")
val gitDir = OS.Path.concat (root, ".git")
val wellKnown = OS.Path.concat (root, ".well-known")
val acme = OS.Path.concat (wellKnown, "acme-challenge")
val () = makeDir sub
val () = makeDir noindex
val () = makeDir gitDir
val () = makeDir wellKnown
val () = makeDir acme
val () = writeText (OS.Path.concat (sub, "index.html")) "sub index\n"
val () = writeText (OS.Path.concat (sub, "page.html")) "page\n"
val () = writeText (OS.Path.concat (noindex, "file.txt")) "file\n"
val () = writeText (OS.Path.concat (gitDir, "config")) "git config\n"
val () = writeText (OS.Path.concat (acme, "token")) "acme token\n"

val () = Posix.FileSys.symlink
  {old = "hello.txt", new = OS.Path.concat (root, "inside-link.txt")}
val () = Posix.FileSys.symlink
  {old = "../outside/secret.txt", new = OS.Path.concat (root, "escape.txt")}
val () = Posix.FileSys.symlink
  {old = "../outside", new = OS.Path.concat (root, "escape-dir")}
val () = Posix.FileSys.symlink
  {old = "../root2", new = OS.Path.concat (root, "sibling-link")}

fun removeTree path =
  let
    val isLink = OS.FileSys.isLink path handle _ => false
  in
    if isLink then
      OS.FileSys.remove path
    else if OS.FileSys.isDir path handle _ => false then
      let
        val dir = OS.FileSys.openDir path
        fun loop () =
          case OS.FileSys.readDir dir of
            NONE => ()
          | SOME name => (removeTree (OS.Path.concat (path, name)); loop ())
        val () = loop ()
        val () = OS.FileSys.closeDir dir
      in
        OS.FileSys.rmDir path
      end
    else
      OS.FileSys.remove path
  end

val () = OS.Process.atExit (fn () => removeTree base handle _ => ())

(* -------------------------------------------------------------------------- *)
(* Helpers                                                                    *)
(* -------------------------------------------------------------------------- *)

fun makeRequestFor version headers method target : Server.request =
  { method = method
  , target = target
  , version = version
  , headers = Array.fromList headers
  , body = Byte.stringToBytes ""
  }

fun makeRequest method target =
  makeRequestFor Version.HTTP_1_1 [(Headers.Host, "localhost")] method target

fun nextHandler _ writer =
  ( Server.setStatus writer 599 "Next"
  ; Server.writeResponse writer (Byte.stringToBytes "next")
  )

fun runVersion middleware method version target =
  TestHttp.captureResponse method version (middleware nextHandler
    (makeRequestFor version [(Headers.Host, "localhost")] method target))

fun runWithHeaders middleware method version target headers =
  TestHttp.captureResponse method version (middleware nextHandler
    (makeRequestFor version headers method target))

fun run middleware method target =
  runVersion middleware method Version.HTTP_1_1 target

fun responseText response = #body response

fun expectStatus expected response =
  thatEq int {expect = expected, actual = #status response}

fun expectBody expected response =
  thatEq string {expect = expected, actual = responseText response}

fun expectHeader name expected response =
  thatEq (option string)
    {expect = SOME expected, actual = TestHttp.header name response}

fun expectNoHeader name response =
  thatEq (option string) {expect = NONE, actual = TestHttp.header name response}

fun allChars ch text =
  List.all (fn actual => actual = ch) (String.explode text)

(* Used by the file-leak test.  Returns ~1 when the platform does not expose
   the process file-descriptor table. *)
fun countOpenFds () =
  (let
     val dir = OS.FileSys.openDir "/proc/self/fd"
     fun loop count =
       case OS.FileSys.readDir dir of
         NONE => count
       | SOME _ => loop (count + 1)
     val count = loop 0
     val () = OS.FileSys.closeDir dir
   in
     count
   end)
  handle _ => ~1

fun expectNext response =
  (expectStatus 599 response; expectBody "next" response)

fun expectForbidden response =
  (expectStatus 403 response; expectBody "Forbidden\n" response)

fun expectServed expectedType expectedBody response =
  ( expectStatus 200 response
  ; expectBody expectedBody response
  ; expectHeader "Content-Type" expectedType response
  ; expectHeader "X-Content-Type-Options" "nosniff" response
  )

val static = Static.middleware root
fun get target =
  run static Method.GET target
fun getWith headers target =
  runWithHeaders static Method.GET Version.HTTP_1_1 target
    ((Headers.Host, "localhost") :: headers)

(* -------------------------------------------------------------------------- *)
(* Tests                                                                      *)
(* -------------------------------------------------------------------------- *)

val () =
  unitTests (* ----------------------------------------------- *)
    (title "Static serves a regular file")
    (test (fn () =>
       let
         val response = get "/hello.txt"
       in
         expectServed "text/plain; charset=utf-8" "hello world\n" response;
         that (Option.isSome (TestHttp.header "Last-Modified" response))
       end)) (* ----------------------------------------------- *)
    (title "Static serves index files and nested paths")
    (test (fn () =>
       let
         val rootIndex = get "/"
         val noSlashIndex = get "/sub"
         val slashIndex = get "/sub/"
         val nested = get "/sub/page.html"
       in
         expectServed "text/html; charset=utf-8" "<h1>home</h1>\n" rootIndex;
         expectServed "text/html; charset=utf-8" "sub index\n" noSlashIndex;
         expectServed "text/html; charset=utf-8" "sub index\n" slashIndex;
         expectServed "text/html; charset=utf-8" "page\n" nested
       end)) (* ----------------------------------------------- *)
    (title "Static ignores the query string and handles HEAD")
    (test (fn () =>
       let
         val withQuery = get "/hello.txt?download=1&name=test"
         val head = run static Method.HEAD "/hello.txt"
       in
         expectServed "text/plain; charset=utf-8" "hello world\n" withQuery;
         expectStatus 200 head;
         expectBody "" head;
         expectHeader "Content-Length" "12" head
       end)) (* ----------------------------------------------- *)
    (title "Static selects common content types")
    (test (fn () =>
       let
         val json = get "/data.json"
         val js = get "/script.js"
         val unknown = get "/noext"
       in
         expectHeader "Content-Type" "application/json" json;
         expectHeader "Content-Type" "text/javascript; charset=utf-8" js;
         expectHeader "Content-Type" "application/octet-stream" unknown
       end)) (* ----------------------------------------------- *)
    (title "Static streams large files with the initial Content-Length")
    (test (fn () =>
       let
         val response = get "/large.bin"
         val body = responseText response
         val raw =
           TestHttp.capture Method.GET Version.HTTP_1_1 (static nextHandler
             (makeRequest Method.GET "/large.bin"))
       in
         expectStatus 200 response;
         expectHeader "Content-Type" "application/octet-stream" response;
         expectHeader "Content-Length" (Int.toString largeSize) response;
         expectNoHeader "Transfer-Encoding" response;
         that (not (String.isSuffix "0\r\n\r\n" raw));
         thatEq int {expect = largeSize, actual = String.size body};
         thatEq bool {expect = true, actual = allChars #"x" body}
       end)) (* ----------------------------------------------- *)
    (title "Static sends Content-Length to HTTP/1.0 clients")
    (test (fn () =>
       let
         val response =
           runVersion static Method.GET Version.HTTP_1_0 "/hello.txt"
       in
         expectServed "text/plain; charset=utf-8" "hello world\n" response;
         expectHeader "Content-Length" "12" response;
         expectNoHeader "Transfer-Encoding" response;
         expectNoHeader "Content-Range" response
       end)) (* ----------------------------------------------- *)
    (title "Static truncates a file that grows while streaming")
    (test (fn () =>
       let
         val () = writeRepeated growPath #"g" growSize
         val chunks = ref []
         val mutated = ref false
         fun sender toVector slice =
           let
             val text = Byte.bytesToString (toVector slice)
           in
             if
               not (!mutated) andalso String.size text > 0
               andalso allChars #"g" text
             then
               ( mutated := true
               ; let
                   val stream = TextIO.openAppend growPath
                 in
                   TextIO.output (stream, String.implode
                     (List.tabulate (50, fn _ => #"G")));
                   TextIO.closeOut stream
                 end
               )
             else
               ();
             chunks := text :: !chunks
           end
         val writer =
           Server.makeWriter (sender Word8VectorSlice.vector)
             (sender Word8ArraySlice.vector) Method.GET Version.HTTP_1_1
         val () = static nextHandler (makeRequest Method.GET "/grow.bin") writer
         val close = Server.finishResponse writer
         val response = TestHttp.parse (String.concat (List.rev (!chunks)))
       in
         thatEq bool {expect = true, actual = !mutated};
         thatEq int {expect = growSize, actual = String.size (#body response)};
         thatEq bool {expect = true, actual = allChars #"g" (#body response)};
         expectHeader "Content-Length" (Int.toString growSize) response;
         thatEq bool {expect = false, actual = close}
       end)) (* ----------------------------------------------- *)
    (title "Static closes the connection when a file shrinks while streaming")
    (test (fn () =>
       let
         val () = writeRepeated shrinkPath #"s" shrinkSize
         val chunks = ref []
         val mutated = ref false
         fun sender toVector slice =
           let
             val text = Byte.bytesToString (toVector slice)
           in
             if
               not (!mutated) andalso String.size text > 0
               andalso allChars #"s" text
             then
               ( mutated := true
               ; let val stream = TextIO.openOut shrinkPath
                 in TextIO.closeOut stream
                 end
               )
             else
               ();
             chunks := text :: !chunks
           end
         val writer =
           Server.makeWriter (sender Word8VectorSlice.vector)
             (sender Word8ArraySlice.vector) Method.GET Version.HTTP_1_1
         val () =
           static nextHandler (makeRequest Method.GET "/shrink.bin") writer
         val close = Server.finishResponse writer
         val response = TestHttp.parse (String.concat (List.rev (!chunks)))
       in
         thatEq bool {expect = true, actual = !mutated};
         thatEq bool {expect = true, actual = close};
         expectHeader "Content-Length" (Int.toString shrinkSize) response;
         expectNoHeader "Transfer-Encoding" response;
         thatEq bool
           {expect = true, actual = String.size (#body response) < shrinkSize};
         thatEq bool {expect = true, actual = allChars #"s" (#body response)}
       end)) (* ----------------------------------------------- *)
    (title "Static streams single, open-ended, and suffix ranges")
    (test (fn () =>
       let
         val single = getWith [(Headers.Range, "bytes=0-4")] "/hello.txt"
         val openEnded = getWith [(Headers.Range, "bytes=6-")] "/hello.txt"
         val suffix = getWith [(Headers.Range, "bytes=-5")] "/hello.txt"
         val wholeSuffix = getWith [(Headers.Range, "bytes=-999")] "/hello.txt"
       in
         expectStatus 206 single;
         expectHeader "Accept-Ranges" "bytes" single;
         expectBody "hello" single;
         expectHeader "Content-Range" "bytes 0-4/12" single;
         expectHeader "Content-Length" "5" single;
         expectNoHeader "Transfer-Encoding" single;
         expectStatus 206 openEnded;
         expectHeader "Accept-Ranges" "bytes" openEnded;
         expectBody "world\n" openEnded;
         expectHeader "Content-Range" "bytes 6-11/12" openEnded;
         expectHeader "Content-Length" "6" openEnded;
         expectStatus 206 suffix;
         expectHeader "Accept-Ranges" "bytes" suffix;
         expectBody "orld\n" suffix;
         expectHeader "Content-Range" "bytes 7-11/12" suffix;
         expectHeader "Content-Length" "5" suffix;
         expectStatus 206 wholeSuffix;
         expectHeader "Accept-Ranges" "bytes" wholeSuffix;
         expectBody "hello world\n" wholeSuffix;
         expectHeader "Content-Range" "bytes 0-11/12" wholeSuffix;
         expectHeader "Content-Length" "12" wholeSuffix
       end)) (* ----------------------------------------------- *)
    (title "Static streams suffix and near-end ranges with 206")
    (test (fn () =>
       let
         val newline = String.str #"\n"
         val lastByte = getWith [(Headers.Range, "bytes=-1")] "/large.bin"
         val nearEnd = getWith [(Headers.Range, "bytes=199990-")] "/large.bin"
         val halfSuffix =
           getWith [(Headers.Range, "bytes=-100000")] "/large.bin"
         val smallLast = getWith [(Headers.Range, "bytes=-1")] "/hello.txt"
         val smallWhole = getWith [(Headers.Range, "bytes=-12")] "/hello.txt"
         val smallNearEnd = getWith [(Headers.Range, "bytes=10-")] "/hello.txt"
       in
         expectStatus 206 lastByte;
         expectBody "x" lastByte;
         expectHeader "Accept-Ranges" "bytes" lastByte;
         expectHeader "Content-Range" "bytes 199999-199999/200000" lastByte;
         expectHeader "Content-Length" "1" lastByte;
         expectNoHeader "Transfer-Encoding" lastByte;
         expectStatus 206 nearEnd;
         expectBody "xxxxxxxxxx" nearEnd;
         expectHeader "Accept-Ranges" "bytes" nearEnd;
         expectHeader "Content-Range" "bytes 199990-199999/200000" nearEnd;
         expectHeader "Content-Length" "10" nearEnd;
         expectStatus 206 halfSuffix;
         expectHeader "Accept-Ranges" "bytes" halfSuffix;
         expectHeader "Content-Range" "bytes 100000-199999/200000" halfSuffix;
         expectHeader "Content-Length" "100000" halfSuffix;
         thatEq int {expect = 100000, actual = String.size (#body halfSuffix)};
         thatEq bool {expect = true, actual = allChars #"x" (#body halfSuffix)};
         expectStatus 206 smallLast;
         expectBody newline smallLast;
         expectHeader "Content-Range" "bytes 11-11/12" smallLast;
         expectHeader "Content-Length" "1" smallLast;
         expectStatus 206 smallWhole;
         expectBody (String.concat ["hello world", newline]) smallWhole;
         expectHeader "Content-Range" "bytes 0-11/12" smallWhole;
         expectHeader "Content-Length" "12" smallWhole;
         expectStatus 206 smallNearEnd;
         expectBody (String.concat ["d", newline]) smallNearEnd;
         expectHeader "Content-Range" "bytes 10-11/12" smallNearEnd;
         expectHeader "Content-Length" "2" smallNearEnd
       end)) (* ----------------------------------------------- *)
    (title "Static returns 416 for unsatisfiable ranges")
    (test (fn () =>
       let
         val tooLarge = getWith [(Headers.Range, "bytes=100-200")] "/hello.txt"
         val empty = getWith [(Headers.Range, "bytes=0-0")] "/empty.bin"
       in
         expectStatus 416 tooLarge;
         expectBody "" tooLarge;
         expectHeader "Content-Range" "bytes */12" tooLarge;
         expectHeader "Content-Length" "0" tooLarge;
         expectNoHeader "Transfer-Encoding" tooLarge;
         expectStatus 416 empty;
         expectBody "" empty;
         expectHeader "Content-Range" "bytes */0" empty;
         expectHeader "Content-Length" "0" empty;
         expectNoHeader "Transfer-Encoding" empty
       end)) (* ----------------------------------------------- *)
    (title "Static buffers multiple ranges into a multipart response")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET /hello.txt HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Range: bytes=0-1,6-7\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnectionWith state static nextHandler
           val response = recvUntil client (fn response =>
             contains "--mlhttp-byteranges-boundary--" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 206 Partial Content\r\n" response
             };
           thatEq bool
             { expect = true
             , actual =
                 contains
                   "Content-Type: multipart/byteranges; boundary=mlhttp-byteranges-boundary"
                   response
             };
           thatEq bool
             { expect = false
             , actual = contains "Transfer-Encoding: chunked" response
             };
           thatEq bool {expect = true, actual = contains "he" response};
           thatEq bool {expect = true, actual = contains "wo" response}
         end))) (* ----------------------------------------------- *)
    (title "Static applies conditional requests without chunked framing")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET /hello.txt HTTP/1.1\r\nHost: localhost\r\n"
              ^ "If-Modified-Since: Thu, 01 Jan 2037 00:00:00 GMT\r\n\r\n"
              ^ "GET /hello.txt HTTP/1.1\r\nHost: localhost\r\n"
              ^ "If-Match: \"nope\"\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnectionWith state static nextHandler
           val response = recvUntil client (fn response =>
             contains "HTTP/1.1 412 Precondition Failed" response
             andalso String.isSuffix "\r\n\r\n" response)
         in
           thatEq int
             { expect = 1
             , actual = countOccurrences "HTTP/1.1 304 Not Modified" response
             };
           thatEq int
             { expect = 1
             , actual =
                 countOccurrences "HTTP/1.1 412 Precondition Failed" response
             };
           thatEq int
             { expect = 1
             , actual = countOccurrences "Content-Length: 0" response
             };
           thatEq bool
             { expect = false
             , actual = contains "Transfer-Encoding: chunked" response
             };
           thatEq bool
             {expect = false, actual = contains "hello world" response};
           thatEq bool
             { expect = true
             , actual =
                 contains "\r\n\r\nHTTP/1.1 412 Precondition Failed" response
             }
         end))) (* ----------------------------------------------- *)
    (title "Static 412 keeps a persistent connection in sync")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET /hello.txt HTTP/1.1\r\nHost: localhost\r\n"
              ^ "If-Match: \"nope\"\r\n\r\n"
              ^ "GET /hello.txt HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Connection: close\r\n\r\n")
           val () = Server.handleConnectionWith state static nextHandler
           val response = recvUntil client (fn response =>
             contains "hello world" response)
         in
           thatEq int
             { expect = 1
             , actual =
                 countOccurrences "HTTP/1.1 412 Precondition Failed" response
             };
           thatEq int
             {expect = 1, actual = countOccurrences "HTTP/1.1 200 OK" response};
           thatEq int
             { expect = 1
             , actual = countOccurrences "Content-Length: 0" response
             };
           thatEq bool
             { expect = false
             , actual = contains "Transfer-Encoding: chunked" response
             };
           thatEq bool
             { expect = true
             , actual = contains "\r\n\r\nHTTP/1.1 200 OK" response
             };
           thatEq bool {expect = true, actual = contains "hello world" response}
         end))) (* ----------------------------------------------- *)
    (title "Static closes the file when sending the response fails")
    (test (fn () =>
       let
         val beforeFds = countOpenFds ()
         fun attempt () =
           let
             val writer =
               Server.makeWriter (fn _ => raise Server.ConnectionClosed)
                 (fn _ => raise Server.ConnectionClosed) Method.GET
                 Version.HTTP_1_1
           in
             ( static nextHandler (makeRequest Method.GET "/large.bin") writer
             ; ()
             )
             handle Server.ConnectionClosed => ()
           end
         val () =
           if beforeFds < 0 then ()
           else List.app (fn _ => attempt ()) (List.tabulate (50, fn i => i))
         val afterFds = countOpenFds ()
       in
         if beforeFds < 0 then ()
         else thatEq bool {expect = true, actual = afterFds <= beforeFds + 2}
       end)) (* ----------------------------------------------- *)
    (title "Static calls the next handler for missing paths")
    (test (fn () =>
       let
         val missing = get "/missing.txt"
         val missingNested = get "/sub/missing.txt"
         val emptyDir = get "/noindex/"
         val directoryFile = get "/noindex/file.txt"
       in
         expectNext missing;
         expectNext missingNested;
         expectNext emptyDir;
         expectServed "text/plain; charset=utf-8" "file\n" directoryFile
       end)) (* ----------------------------------------------- *)
    (title "Static only handles GET and HEAD")
    (test (fn () =>
       let
         val post = run static Method.POST "/hello.txt"
         val put = run static Method.PUT "/hello.txt"
         val delete = run static Method.DELETE "/hello.txt"
       in
         expectNext post;
         expectNext put;
         expectNext delete
       end)) (* ----------------------------------------------- *)
    (title "Static rejects parent directory traversal")
    (test (fn () =>
       let
         val attacks =
           [ "/../outside/secret.txt"
           , "/../../outside/secret.txt"
           , "/sub/../../outside/secret.txt"
           , "/sub/../hello.txt"
           , "/./hello.txt"
           , "/../root2/secret.txt"
           , "/sibling-link/secret.txt"
           , "/.well-known/../../outside/secret.txt"
           ]
       in
         List.app (fn target => expectForbidden (get target)) attacks
       end)) (* ----------------------------------------------- *)
    (title "Static rejects encoded traversal and separators")
    (test (fn () =>
       let
         val attacks =
           [ "/%2e%2e/outside/secret.txt"
           , "/%2E%2E/outside/secret.txt"
           , "/sub/%2e%2e/%2e%2e/outside/secret.txt"
           , "/..%2foutside%2fsecret.txt"
           , "/..%2Foutside%2Fsecret.txt"
           , "/%2e%2e%2foutside%2fsecret.txt"
           , "/..%5coutside%5csecret.txt"
           , "/sub\\..\\..\\outside\\secret.txt"
           , "/hello.txt%2f..%2f..%2foutside%2fsecret.txt"
           ]
       in
         List.app (fn target => expectForbidden (get target)) attacks
       end)) (* ----------------------------------------------- *)
    (title "Static does not escape through double encoding")
    (test (fn () =>
       let val response = get "/%252e%252e/outside/secret.txt"
       in expectNext response
       end)) (* ----------------------------------------------- *)
    (title "Static rejects malformed escapes and control bytes")
    (test (fn () =>
       let
         val malformed = ["/hello%2", "/hello%zz.txt", "/hello%0.txt"]
         val unsafe =
           ["/hello.txt%00", "/hello%0a.txt", "/hello%0d.txt", "/hello%7f.txt"]
       in
         List.app
           (fn target =>
              thatEq int {expect = 400, actual = #status (get target)})
           malformed;
         List.app (fn target => expectForbidden (get target)) unsafe
       end)) (* ----------------------------------------------- *)
    (title "Static allows .well-known but blocks other dot-prefixed files")
    (test (fn () =>
       let
         val served =
           [ ("/.well-known/acme-challenge/token", "acme token\n")
           , ("/%2ewell-known/acme-challenge/token", "acme token\n")
           ]
         val blocked =
           [ "/.secret"
           , "/.git/config"
           , "/%2esecret"
           , "/%2Egit/config"
           , "/.well-known/../.secret"
           , "/.well-known/.hidden"
           , "/sub/.well-known/token"
           ]
       in
         List.app
           (fn (target, body) =>
              let val response = get target
              in expectStatus 200 response; expectBody body response
              end) served;
         List.app (fn target => expectForbidden (get target)) blocked
       end)) (* ----------------------------------------------- *)
    (title "Static decodes escapes without changing segment structure")
    (test (fn () =>
       let
         val encodedDot = get "/hello%2Etxt"
         val encodedSpace = get "/space%20name.txt"
         val repeatedSlashes = get "//sub//page.html"
         val trailingSlashes = get "/sub///"
       in
         expectServed "text/plain; charset=utf-8" "hello world\n" encodedDot;
         expectServed "text/plain; charset=utf-8" "spaced\n" encodedSpace;
         expectServed "text/html; charset=utf-8" "page\n" repeatedSlashes;
         expectServed "text/html; charset=utf-8" "sub index\n" trailingSlashes
       end)) (* ----------------------------------------------- *)
    (title "Static resolves symlinks and rejects escapes")
    (test (fn () =>
       let
         val inside = get "/inside-link.txt"
       in
         expectServed "text/plain; charset=utf-8" "hello world\n" inside;
         expectForbidden (get "/escape.txt");
         expectForbidden (get "/escape-dir/secret.txt")
       end)) (* ----------------------------------------------- *)
    (title "Static accepts a relative root path")
    (test (fn () =>
       let
         val relativeRoot =
           OS.Path.mkRelative {path = root, relativeTo = OS.FileSys.getDir ()}
         val relativeStatic = Static.middleware relativeRoot
         val response = run relativeStatic Method.GET "/hello.txt"
       in
         expectServed "text/plain; charset=utf-8" "hello world\n" response
       end)) (* ----------------------------------------------- *)
    (title "Static only accepts origin-form targets")
    (test (fn () =>
       let
         val absolute = get "http://example.com/hello.txt"
         val relative = get "hello.txt"
         val star = get "*"
         val fragment = get "/hello.txt#part"
       in
         expectNext absolute;
         expectNext relative;
         expectNext star;
         thatEq int {expect = 400, actual = #status fragment}
       end)) (* ----------------------------------------------- *)
    (title "Server middleware helpers compose handlers")
    (test (fn () =>
       let
         fun marking name next request writer =
           (Server.addHeader writer name "yes"; next request writer)
         val applied =
           TestHttp.captureResponse Method.GET Version.HTTP_1_1
             ((marking (Headers.Custom "X-Applied")) nextHandler
                (makeRequest Method.GET "/missing"))
         val chained =
           TestHttp.captureResponse Method.GET Version.HTTP_1_1
             (Server.applyMiddlewares
                [ marking (Headers.Custom "X-One")
                , marking (Headers.Custom "X-Two")
                ] nextHandler (makeRequest Method.GET "/missing"))
       in
         expectNext applied;
         expectHeader "X-Applied" "yes" applied;
         expectNext chained;
         expectHeader "X-One" "yes" chained;
         expectHeader "X-Two" "yes" chained
       end)) (* ----------------------------------------------- *)
    (title "Server.routeRequestWith runs middleware before the router")
    (test (fn () =>
       let
         val router: (Server.request, Server.response_writer -> unit) Router.t =
           Router.create ()
         val () = Router.addHandler router Method.GET "/health" (fn _ =>
           fn _ =>
             fn writer => Server.writeResponse writer (Byte.stringToBytes "ok"))
         val handler = Server.routeRequestWith (Static.middleware root) router
         fun dispatch request =
           TestHttp.captureResponse (#method request) (#version request)
             (handler request)
         val fileResponse = dispatch (makeRequest Method.GET "/hello.txt")
         val routeResponse = dispatch (makeRequest Method.GET "/health")
       in
         expectServed "text/plain; charset=utf-8" "hello world\n" fileResponse;
         thatEq int {expect = 200, actual = #status routeResponse};
         thatEq string {expect = "ok", actual = responseText routeResponse}
       end)) (* ----------------------------------------------- *)
    (title "Server.handleConnectionWith serves static files over a socket")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             "GET /hello.txt HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
           val () =
             Server.handleConnectionWith state (Static.middleware root) (fn _ =>
               fn writer =>
                 ( Server.setStatus writer 404 "Not Found"
                 ; Server.writeResponse writer (Byte.stringToBytes "not static")
                 ))
           val response = recvUntil client (fn response =>
             contains "hello world" response)
         in
           thatEq bool
             {expect = true, actual = contains "HTTP/1.1 200 OK" response};
           thatEq bool {expect = true, actual = contains "hello world" response};
           thatEq bool
             { expect = true
             , actual =
                 contains "Content-Type: text/plain; charset=utf-8" response
             };
           thatEq bool
             {expect = true, actual = contains "Content-Length: 12" response};
           thatEq bool
             { expect = false
             , actual = contains "Transfer-Encoding: chunked" response
             };
           thatEq bool {expect = false, actual = contains "0\r\n\r\n" response}
         end))) $
