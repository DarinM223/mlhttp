open Generic UnitTest

fun eval (router: (unit, string) Router.t) method target =
  case Router.find router method target of
    Router.Found (handler, context) => handler () context
  | Router.MethodNotAllowed => "<405>"
  | Router.NotFound => "<404>"

fun optionOr default value =
  case value of
    NONE => default
  | SOME value => value

val () =
  unitTests (* ----------------------------------------------- *)
    (title "Router matches static routes and extracts parameters")
    (test (fn () =>
       let
         val router: (unit, string) Router.t = Router.create ()
         val () = Router.addHandler router Method.GET "/health" (fn () =>
           fn _ => "ok")
         val () =
           Router.addHandler router Method.GET "/users/:id/posts" (fn () =>
             fn context =>
               "id=" ^ optionOr "?" (Router.param context "id") ^ ";age="
               ^ optionOr "?" (Router.query context "age"))
       in
         thatEq string
           {expect = "ok", actual = eval router Method.GET "/health"};
         thatEq string
           { expect = "id=42;age=2"
           , actual = eval router Method.GET "/users/42/posts?age=2"
           };
         thatEq string
           { expect = "<404>"
           , actual = eval router Method.GET "/users/42/posts/extra"
           }
       end)) (* ----------------------------------------------- *)
    (title "Router prefers static routes over parameters")
    (test (fn () =>
       let
         val router: (unit, string) Router.t = Router.create ()
         val () =
           Router.addHandler router Method.GET "/users/new/posts" (fn () =>
             fn _ => "static")
         val () =
           Router.addHandler router Method.GET "/users/:id/posts" (fn () =>
             fn context => "param:" ^ optionOr "?" (Router.param context "id"))
       in
         thatEq string
           { expect = "static"
           , actual = eval router Method.GET "/users/new/posts"
           };
         thatEq string
           { expect = "param:old"
           , actual = eval router Method.GET "/users/old/posts"
           }
       end)) (* ----------------------------------------------- *)
    (title "Router backtracks from a partial static match to a parameter")
    (test (fn () =>
       let
         val router: (unit, string) Router.t = Router.create ()
         val () =
           Router.addHandler router Method.GET "/users/new/posts" (fn () =>
             fn _ => "static")
         val () =
           Router.addHandler router Method.GET "/users/:id/settings" (fn () =>
             fn context => "param:" ^ optionOr "?" (Router.param context "id"))
       in
         thatEq string
           { expect = "param:new"
           , actual = eval router Method.GET "/users/new/settings"
           }
       end)) (* ----------------------------------------------- *)
    (title "Router reports method not allowed and not found")
    (test (fn () =>
       let
         val router: (unit, string) Router.t = Router.create ()
         val () = Router.addHandler router Method.GET "/items/:id" (fn () =>
           fn _ => "get")
         val () = Router.addHandler router Method.DELETE "/items/:id" (fn () =>
           fn _ => "delete")
       in
         thatEq string
           {expect = "get", actual = eval router Method.GET "/items/7"};
         thatEq string
           {expect = "delete", actual = eval router Method.DELETE "/items/7"};
         thatEq string
           {expect = "<405>", actual = eval router Method.POST "/items/7"};
         thatEq string
           {expect = "<404>", actual = eval router Method.GET "/nope"}
       end)) (* ----------------------------------------------- *)
    (title "Router mounts a child router and combines parameters")
    (test (fn () =>
       let
         val child: (unit, string) Router.t = Router.create ()
         val () = Router.addHandler child Method.GET "/users/:userId" (fn () =>
           fn context =>
             "version=" ^ optionOr "?" (Router.param context "version")
             ^ ";user=" ^ optionOr "?" (Router.param context "userId"))
         val parent: (unit, string) Router.t = Router.create ()
         val () = Router.addChild parent "/api/:version" child
       in
         thatEq string
           { expect = "version=v1;user=7"
           , actual = eval parent Method.GET "/api/v1/users/7?debug=1"
           };
         thatEq string
           { expect = "<405>"
           , actual = eval parent Method.POST "/api/v1/users/7"
           }
       end)) (* ----------------------------------------------- *)
    (title "Router requires a path segment boundary when mounting a child")
    (test (fn () =>
       let
         val child: (unit, string) Router.t = Router.create ()
         val () = Router.addHandler child Method.GET "x" (fn () =>
           fn _ => "no-boundary")
         val () = Router.addHandler child Method.GET "/x" (fn () =>
           fn _ => "child")
         val parent: (unit, string) Router.t = Router.create ()
         val () = Router.addChild parent "/api" child
       in
         thatEq string
           {expect = "child", actual = eval parent Method.GET "/api/x"};
         thatEq string
           {expect = "<404>", actual = eval parent Method.GET "/apix"};
         thatEq string
           {expect = "<404>", actual = eval parent Method.GET "/api"};
         thatEq string
           {expect = "<404>", actual = eval parent Method.POST "/api"}
       end)) (* ----------------------------------------------- *)
    (title "Router reads the first query value and empty values")
    (test (fn () =>
       let
         val router: (unit, string) Router.t = Router.create ()
         val () = Router.addHandler router Method.GET "/search" (fn () =>
           fn context =>
             "q=" ^ optionOr "?" (Router.query context "q") ^ ";empty="
             ^ optionOr "?" (Router.query context "empty") ^ ";flag="
             ^ optionOr "?" (Router.query context "flag"))
       in
         thatEq string
           { expect = "q=hello;empty=;flag=?"
           , actual = eval router Method.GET "/search?q=hello&q=world&empty="
           }
       end)) (* ----------------------------------------------- *)
    (title "Router accepts a query string in a route pattern")
    (test (fn () =>
       let
         val router: (unit, string) Router.t = Router.create ()
         val () =
           Router.addHandler router Method.GET "/users/:id/posts?age=2"
             (fn () =>
                fn context =>
                  "id=" ^ optionOr "?" (Router.param context "id") ^ ";age="
                  ^ optionOr "?" (Router.query context "age"))
       in
         thatEq string
           { expect = "id=42;age=2"
           , actual = eval router Method.GET "/users/42/posts?age=2"
           }
       end)) (* ----------------------------------------------- *)
    (title "Router dispatches through the server")
    (test (fn () =>
       let
         val router: (Server.request, Server.response) Router.t =
           Router.create ()
         val () = Router.addHandler router Method.GET "/hello/:name" (fn _ =>
           fn context =>
             Server.addResponseHeader "Content-Type" "text/plain; charset=utf-8"
               (Server.response200 (Byte.stringToBytes
                  ("hi " ^ optionOr "?" (Router.param context "name")))))
         fun request method target : Server.request =
           { method = method
           , target = target
           , version = Version.HTTP_1_1
           , headers = Array.fromList [("host", "localhost")]
           , body = Byte.stringToBytes ""
           }
         val ok = Server.routeRequest router (request Method.GET "/hello/ada")
         val headOk = Server.routeRequest router
           (request Method.HEAD "/hello/ada")
         val missing = Server.routeRequest router
           (request Method.GET "/missing")
         val wrongMethod = Server.routeRequest router
           (request Method.POST "/hello/ada")
       in
         thatEq string
           { expect = "hi ada"
           , actual = Byte.bytesToString (Server.responseBody ok)
           };
         thatEq string
           { expect = "hi ada"
           , actual = Byte.bytesToString (Server.responseBody headOk)
           };
         thatEq string
           { expect = "Not Found\n"
           , actual = Byte.bytesToString (Server.responseBody missing)
           };
         thatEq string
           { expect = "Method Not Allowed\n"
           , actual = Byte.bytesToString (Server.responseBody wrongMethod)
           };
         thatEq (option string)
           { expect = SOME "GET, HEAD"
           , actual = Server.responseHeader "Allow" wrongMethod
           }
       end)) (* ----------------------------------------------- *)
    (title "Router rejects a parameter with a literal suffix")
    (test (fn () =>
       let
         val router: (unit, string) Router.t = Router.create ()
         fun rejects path =
           ( Router.addHandler router Method.GET path (fn _ => fn _ => "x")
           ; false
           )
           handle Router.BadRoute _ => true
       in
         that (rejects "/:file.json");
         that (rejects "/files/:name.:ext")
       end)) (* ----------------------------------------------- *)
    (title "Router tries mounts in the order they were added")
    (test (fn () =>
       let
         fun child name =
           let
             val child: (unit, string) Router.t = Router.create ()
             val () = Router.addHandler child Method.GET "/x" (fn _ =>
               fn _ => name)
           in
             child
           end
         val parent: (unit, string) Router.t = Router.create ()
         val () = Router.addChild parent "/api" (child "first")
         val () = Router.addChild parent "/api" (child "second")
         val beforeParent = eval parent Method.GET "/api/x"
         val () = Router.addHandler parent Method.GET "/api/x" (fn _ =>
           fn _ => "parent")
         val afterParent = eval parent Method.GET "/api/x"
       in
         thatEq string {expect = "first", actual = beforeParent};
         thatEq string {expect = "parent", actual = afterParent}
       end)) (* ----------------------------------------------- *)
    (title "Router mounts every method from a child router")
    (test (fn () =>
       let
         val child: (unit, string) Router.t = Router.create ()
         val () = Router.addHandler child Method.GET "/users" (fn _ =>
           fn _ => "get")
         val () = Router.addHandler child Method.POST "/users" (fn _ =>
           fn _ => "post")
         val parent: (unit, string) Router.t = Router.create ()
         val () = Router.addChild parent "/api" child
       in
         thatEq string
           {expect = "get", actual = eval parent Method.GET "/api/users"};
         thatEq string
           {expect = "post", actual = eval parent Method.POST "/api/users"}
       end)) $
