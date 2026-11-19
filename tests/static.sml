open Generic UnitTest

structure Static = StaticFn(Server)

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
val largeSize = 200000
val () = writeRepeated (OS.Path.concat (root, "large.bin")) #"x" largeSize
val () = writeText (OS.Path.concat (outside, "secret.txt")) "TOP SECRET\n"
val () = writeText (OS.Path.concat (sibling, "secret.txt")) "SIBLING SECRET\n"

val sub = OS.Path.concat (root, "sub")
val noindex = OS.Path.concat (root, "noindex")
val gitDir = OS.Path.concat (root, ".git")
val () = makeDir sub
val () = makeDir noindex
val () = makeDir gitDir
val () = writeText (OS.Path.concat (sub, "index.html")) "sub index\n"
val () = writeText (OS.Path.concat (sub, "page.html")) "page\n"
val () = writeText (OS.Path.concat (noindex, "file.txt")) "file\n"
val () = writeText (OS.Path.concat (gitDir, "config")) "git config\n"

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

fun makeRequest method target : Server.request =
  { method = method
  , target = target
  , version = Version.HTTP_1_1
  , headers = Array.fromList [("host", "localhost")]
  , body = Byte.stringToBytes ""
  }

fun nextHandler _ writer =
  ( Server.setStatus writer 599 "Next"
  ; Server.writeResponse writer (Byte.stringToBytes "next")
  )

fun run middleware method target =
  TestHttp.captureResponse method Version.HTTP_1_1 (middleware nextHandler
    (makeRequest method target))

fun responseText response = #body response

fun expectStatus expected response =
  thatEq int {expect = expected, actual = #status response}

fun expectBody expected response =
  thatEq string {expect = expected, actual = responseText response}

fun expectHeader name expected response =
  thatEq (option string)
    {expect = SOME expected, actual = TestHttp.header name response}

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
    (title "Static streams large files in chunks")
    (test (fn () =>
       let
         val response = get "/large.bin"
         val body = responseText response
       in
         expectStatus 200 response;
         expectHeader "Content-Type" "application/octet-stream" response;
         expectHeader "Content-Length" (Int.toString largeSize) response;
         thatEq int {expect = largeSize, actual = String.size body};
         thatEq bool
           { expect = true
           , actual = List.all (fn ch => ch = #"x") (String.explode body)
           }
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
    (title "Static refuses hidden files")
    (test (fn () =>
       let
         val attacks =
           [ "/.secret"
           , "/.git/config"
           , "/%2esecret"
           , "/%2Egit/config"
           , "/sub/../.secret"
           ]
       in
         List.app (fn target => expectForbidden (get target)) attacks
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
             ((marking "X-Applied") nextHandler
                (makeRequest Method.GET "/missing"))
         val chained =
           TestHttp.captureResponse Method.GET Version.HTTP_1_1
             (Server.applyMiddlewares [marking "X-One", marking "X-Two"]
                nextHandler (makeRequest Method.GET "/missing"))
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
             }
         end))) $
