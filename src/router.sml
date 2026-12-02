(* An HTTP router built on [Radix].

   Route paths may contain parameters such as [:id] and a query string such
   as [?age=2].  Only the path is inserted into the radix tree; query
   parameters are read from the request target when the handler asks for
   them.

   Parameters and query values are reported as spans into the request target
   instead of freshly allocated strings.  [Router.param] and [Router.query]
   are convenience wrappers that allocate a substring; [paramSpan] and
   [querySpan] return the zero-copy representation.

   A router owns reusable capture buffers.  Lookups on one router instance
   therefore must not overlap; use a separate router per concurrent
   connection, or serialize lookups.  The context returned by [find] points
   into those buffers and is valid until the next lookup on the same router. *)
structure Router =
struct
  (* Raised when a route pattern is malformed. *)
  exception BadRoute of string

  (* A span into the request target. *)
  type capture = {start: int, len: int}

  structure CaptureArray = MonoArrayFn(type elem = capture)
  structure CaptureDynarray = DynamicArrayFn(CaptureArray)
  structure NameArray = MonoArrayFn(type elem = string)
  structure NameDynarray = DynamicArrayFn(NameArray)

  type context =
    { paramNames: NameDynarray.array
    , paramValues: CaptureDynarray.array
    , paramCount: int
    , target: string
    , queryStart: int
    , queryEnd: int
    }

  (* Handlers receive the request first and the extracted route information
     second.  The request type is supplied by the server functor. *)
  type ('req, 'a) handler = 'req -> context -> 'a

  type ('req, 'a) match_state =
    { values: CaptureDynarray.array
    , names: NameDynarray.array
    , count: int ref
    , base: int ref
    , text: string ref
    , endPos: int ref
    , queryStart: int ref
    , queryEnd: int ref
    , method: Method.t ref
    , pathMatched: bool ref
    , found: (('req, 'a) handler * context) option ref
    }

  datatype ('req, 'a) t =
    Router of {tree: ('req, 'a) entry Radix.t, state: ('req, 'a) match_state}
  and ('req, 'a) entry =
    Entry of
      { routes: ('req, 'a) route option array
      , children: ('req, 'a) mount list ref
      }
  and ('req, 'a) route =
    Route of {handler: ('req, 'a) handler, paramNames: string array}
  and ('req, 'a) mount =
    Mount of {router: ('req, 'a) t, paramNames: string array}

  datatype ('req, 'a) match =
    Found of ('req, 'a) handler * context
  | MethodNotAllowed
  | NotFound

  val methodCount = 9

  fun methodIndex Method.GET = 0
    | methodIndex Method.HEAD = 1
    | methodIndex Method.POST = 2
    | methodIndex Method.PUT = 3
    | methodIndex Method.DELETE = 4
    | methodIndex Method.CONNECT = 5
    | methodIndex Method.OPTIONS = 6
    | methodIndex Method.TRACE = 7
    | methodIndex Method.PATCH = 8

  val wildcardByte: Word8.word = 0w0
  val delimiterByte: Word8.word = Byte.charToByte #"/"
  val defaultCapture = {start = 0, len = 0}
  val initialCapacity = 8

  fun captureValue (state: ('req, 'a) match_state) index start len =
    CaptureDynarray.update (#values state, index, {start = start, len = len})

  fun storeNames (state: ('req, 'a) match_state) (paramNames: string array) =
    let
      val base = !(#base state)
      val count = !(#count state)
      val names = #names state
      val available = Array.length paramNames
      val needed = count - base
      fun loop i =
        if i >= needed then
          ()
        else
          ( NameDynarray.update
              ( names
              , base + i
              , if i < available then Unsafe.Array.sub (paramNames, i) else ""
              )
          ; loop (i + 1)
          )
    in
      loop 0
    end

  fun contextOf (state: ('req, 'a) match_state) : context =
    { paramNames = #names state
    , paramValues = #values state
    , paramCount = !(#count state)
    , target = !(#text state)
    , queryStart = !(#queryStart state)
    , queryEnd = !(#queryEnd state)
    }

  fun matchRouterInto (state: ('req, 'a) match_state)
    (Router {tree, ...} : ('req, 'a) t) text start len =
    let
      val savedBase = !(#base state)
      val () = (#base state) := !(#count state)
      val result =
        Radix.findMatchString tree text start len wildcardByte delimiterByte
          (#count state) captureValue acceptEntry state
      val () = (#base state) := savedBase
    in
      result
    end
  and acceptEntry (state: ('req, 'a) match_state) (Entry {routes, children}) pos =
    let
      val index = methodIndex (!(#method state))
      fun hasRoute i =
        if i >= methodCount then
          false
        else
          (case Unsafe.Array.sub (routes, i) of
             NONE => hasRoute (i + 1)
           | SOME _ => true)
      fun tryMounts mounts =
        case mounts of
          nil => false
        | mount :: rest =>
            if acceptMount state mount pos then true else tryMounts rest
      fun tryMethod () =
        case Unsafe.Array.sub (routes, index) of
          NONE => tryMounts (!children)
        | SOME route =>
            if acceptRoute state route pos then true else tryMounts (!children)
    in
      ( if pos = !(#endPos state) andalso hasRoute 0 then
          (#pathMatched state) := true
        else
          ()
      ; tryMethod ()
      )
    end
  and acceptRoute (state: ('req, 'a) match_state) (Route {handler, paramNames})
    pos =
    if pos = !(#endPos state) then
      ( storeNames state paramNames
      ; (#found state) := SOME (handler, contextOf state)
      ; true
      )
    else
      false
  and acceptMount (state: ('req, 'a) match_state) (Mount {router, paramNames})
    pos =
    if pos = !(#endPos state) orelse String.sub (!(#text state), pos) = #"/" then
      ( storeNames state paramNames
      ; matchRouterInto state router (!(#text state)) pos
          (!(#endPos state) - pos)
      )
    else
      false

  fun find (router as Router {state, ...} : ('req, 'a) t) method target =
    let
      val length = String.size target
      fun queryIndex i =
        if i >= length then length
        else if String.sub (target, i) = #"?" then i
        else queryIndex (i + 1)
      val pathLength = queryIndex 0
      val queryStart = if pathLength < length then pathLength + 1 else length
      val () = (#method state) := method
      val () = (#text state) := target
      val () = (#endPos state) := pathLength
      val () = (#queryStart state) := queryStart
      val () = (#queryEnd state) := length
      val () = (#count state) := 0
      val () = (#base state) := 0
      val () = (#pathMatched state) := false
      val () = (#found state) := NONE
      val _ = matchRouterInto state router target 0 pathLength
    in
      case !(#found state) of
        SOME result => Found result
      | NONE => if !(#pathMatched state) then MethodNotAllowed else NotFound
    end

  fun isParamChar ch =
    (ch >= #"a" andalso ch <= #"z") orelse (ch >= #"A" andalso ch <= #"Z")
    orelse (ch >= #"0" andalso ch <= #"9") orelse ch = #"_"

  (* Returns the exclusive end of a parameter name when one starts at [i].
     A parameter must start a path segment, have a non-empty name, and
     occupy the whole segment; a suffix such as [/:file.json] is rejected. *)
  fun paramAt path pathLength i =
    if
      i < pathLength andalso String.sub (path, i) = #":"
      andalso (i = 0 orelse String.sub (path, i - 1) = #"/")
      andalso i + 1 < pathLength andalso isParamChar (String.sub (path, i + 1))
    then
      let
        fun loop j =
          if j < pathLength andalso isParamChar (String.sub (path, j)) then
            loop (j + 1)
          else
            j
        val stop = loop (i + 1)
      in
        if stop < pathLength andalso String.sub (path, stop) <> #"/" then
          raise BadRoute path
        else
          SOME stop
      end
    else
      NONE

  fun pathLength path =
    let
      val length = String.size path
      fun loop i =
        if i >= length then length
        else if String.sub (path, i) = #"?" then i
        else loop (i + 1)
    in
      loop 0
    end

  fun scanParams path pathLength i count outputLength =
    if i >= pathLength then
      (count, outputLength)
    else
      case paramAt path pathLength i of
        SOME stop =>
          scanParams path pathLength stop (count + 1) (outputLength + 1)
      | NONE => scanParams path pathLength (i + 1) count (outputLength + 1)

  (* Replaces [":name"] with a single wildcard byte.  The query string is not
     part of the radix key; it is looked up on the request target instead. *)
  fun normalizePath path =
    let
      val pathLength = pathLength path
      val (paramCount, outputLength) = scanParams path pathLength 0 0 0
      val names = Array.array (paramCount, "")
      val output = CharArray.array (outputLength, #"\000")
      fun loop i out nameIndex =
        if i >= pathLength then
          ()
        else
          case paramAt path pathLength i of
            SOME stop =>
              ( CharArray.update (output, out, #"\000")
              ; Unsafe.Array.update (names, nameIndex, String.substring
                  (path, i + 1, stop - i - 1))
              ; loop stop (out + 1) (nameIndex + 1)
              )
          | NONE =>
              ( CharArray.update (output, out, String.sub (path, i))
              ; loop (i + 1) (out + 1) nameIndex
              )
      val () = loop 0 0 0
    in
      (CharArray.vector output, names)
    end

  fun create () : ('req, 'a) t =
    let
      val state =
        { values = CaptureDynarray.array (initialCapacity, defaultCapture)
        , names = NameDynarray.array (initialCapacity, "")
        , count = ref 0
        , base = ref 0
        , text = ref ""
        , endPos = ref 0
        , queryStart = ref 0
        , queryEnd = ref 0
        , method = ref Method.GET
        , pathMatched = ref false
        , found = ref NONE
        }
    in
      Router {tree = Radix.create (), state = state}
    end

  fun getOrCreateEntry (tree: ('req, 'a) entry Radix.t) key =
    case Radix.findString tree key of
      SOME entry => entry
    | NONE =>
        let
          val entry: ('req, 'a) entry = Entry
            {routes = Array.array (methodCount, NONE), children = ref []}
        in
          Radix.insert tree key entry;
          entry
        end

  fun addRoute (Router {tree, ...} : ('req, 'a) t) (method: Method.t)
    (path: string) (handler: ('req, 'a) handler) =
    let
      val (key, paramNames) = normalizePath path
      val route = Route {handler = handler, paramNames = paramNames}
      val entry = getOrCreateEntry tree key
    in
      case entry of
        Entry {routes, ...} =>
          Unsafe.Array.update (routes, methodIndex method, SOME route)
    end

  fun addHandler router method path handler =
    addRoute router method path handler

  (* Mounts [child] at [path] for every method.  Handlers registered directly
     on the parent take precedence; mounts are tried in the order they were
     added. *)
  fun addChild (Router {tree, ...} : ('req, 'a) t) (path: string)
    (child: ('req, 'a) t) =
    let
      val (key, paramNames) = normalizePath path
      val entry = getOrCreateEntry tree key
    in
      case entry of
        Entry {children, ...} =>
          children
          := !children @ [Mount {router = child, paramNames = paramNames}]
    end

  fun paramSpan (context: context) name =
    let
      val names = #paramNames context
      val values = #paramValues context
      val count = #paramCount context
      fun loop i =
        if i >= count then
          NONE
        else if NameDynarray.sub (names, i) = name then
          SOME (CaptureDynarray.sub (values, i))
        else
          loop (i + 1)
    in
      loop 0
    end

  fun param (context: context) name =
    case paramSpan context name of
      NONE => NONE
    | SOME {start, len} => SOME (String.substring (#target context, start, len))

  fun paramCount (context: context) = #paramCount context

  fun paramAt (context: context) index =
    if index < 0 orelse index >= #paramCount context then
      NONE
    else
      SOME
        ( NameDynarray.sub (#paramNames context, index)
        , CaptureDynarray.sub (#paramValues context, index)
        )

  fun equalName text start len name =
    len = String.size name
    andalso
    let
      fun loop i =
        i >= len
        orelse
        (String.sub (text, start + i) = String.sub (name, i)
         andalso loop (i + 1))
    in
      loop 0
    end

  fun querySpan (context: context) name =
    let
      val text = #target context
      val stop = #queryEnd context
      fun separator i =
        if i >= stop then stop
        else if String.sub (text, i) = #"&" then i
        else separator (i + 1)
      fun equals i =
        if i >= stop then
          ~1
        else
          case String.sub (text, i) of
            #"&" => ~1
          | #"=" => i
          | _ => equals (i + 1)
      fun loop i =
        if i >= stop then
          NONE
        else
          let
            val finish = separator i
            val equalsAt = equals i
          in
            if
              equalsAt >= 0 andalso equalsAt < finish
              andalso equalName text i (equalsAt - i) name
            then
              let val valueStart = equalsAt + 1
              in SOME {start = valueStart, len = finish - valueStart}
              end
            else
              loop (if finish < stop then finish + 1 else stop)
          end
    in
      loop (#queryStart context)
    end

  fun query (context: context) name =
    case querySpan context name of
      NONE => NONE
    | SOME {start, len} => SOME (String.substring (#target context, start, len))
end
