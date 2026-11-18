signature SERVER =
sig
  (* Transport socket type. *)
  type 'a sock

  (* Connection state. *)
  type 'a t

  (* Response under construction. *)
  type response

  type request =
    { method: Method.t
    , target: string
    , version: Version.t
    , headers: (string * string) array
    , body: Word8Vector.vector
    }

  type middleware = (request -> response) -> request -> response

  type entity_tag = {weak: bool, tag: string}
  type byte_range = {first: int, last: int}

  datatype request_status = NeedMore | Continue | Close

  datatype precondition = Proceed | NotModified | PreconditionFailed

  datatype range_selection =
    NoRanges
  | Ranges of byte_range list
  | UnsatisfiableRange

  exception ConnectionClosed
  exception BadRequest of string
  exception UnsupportedExpectation

  (* Connection handling. *)
  val init: 'a sock -> 'a t
  val handleConnection: 'a t -> (request -> response) -> unit
  val handleConnectionRouter: 'a t -> (request, response) Router.t -> unit
  val routeRequest: (request, response) Router.t -> request -> response
  val sendResponse: 'a t -> response -> unit

  (* Middleware helpers. *)
  val applyMiddlewares: middleware list -> middleware
  val routeRequestWith: middleware
                        -> (request, response) Router.t
                        -> request
                        -> response
  val handleConnectionWith: 'a t -> middleware -> (request -> response) -> unit
  val handleConnectionRouterWith: 'a t
                                  -> middleware
                                  -> (request, response) Router.t
                                  -> unit

  (* Lower-level request parsing. *)
  val readRequestLine: 'a t
                       -> {method: Method.t, target: Span.t, version: Version.t}
  val readChunk: 'a t -> Span.t
  val parseHeaders: 'a t -> request_status
  val readAllHeaders: 'a t -> request_status
  val readBody: 'a t -> Word8Vector.vector
  val validateHost: 'a t -> Version.t -> (string * Int32.int option) option

  (* Request header accessors. *)
  val headerCount: 'a t -> Headers.t -> int
  val getHeader: 'a t -> Headers.t -> Span.t option
  val getHeaderString: 'a t -> Headers.t -> string option
  val getContentLength: 'a t -> int option
  val getContentType: 'a t -> Parser.content_type option
  val getContentRange: 'a t -> Parser.content_range option
  val getAccept: 'a t -> Parser.media_range list
  val getAcceptEncoding: 'a t -> Parser.weighted_token list
  val getAcceptLanguage: 'a t -> Parser.weighted_token list
  val getAcceptCharset: 'a t -> Parser.weighted_token list
  val getTransferEncodings: 'a t -> Parser.weighted_token list
  val getTE: 'a t -> Parser.weighted_token list
  val getConnectionTokens: 'a t -> string list
  val getUpgradeTokens: 'a t -> string list
  val getVaryTokens: 'a t -> string list
  val getAcceptRangeTokens: 'a t -> string list
  val getRanges: 'a t -> (Int64.int * Int64.int) list option
  val getRange: 'a t -> (Int64.int * Int64.int) list option
  val getETag: 'a t -> (bool * string) option
  val getIfMatch: 'a t -> (Parser.match_cond * (bool * string) list) option
  val getIfNoneMatch: 'a t -> (Parser.match_cond * (bool * string) list) option
  val getIfRange: 'a t -> Parser.if_range option
  val getDate: 'a t -> Date.date option
  val getExpires: 'a t -> Date.date option
  val getLastModified: 'a t -> Date.date option
  val getIfModifiedSince: 'a t -> Date.date option
  val getIfUnmodifiedSince: 'a t -> Date.date option
  val getCacheControl: 'a t -> Parser.cache_directive list
  val getCookies: 'a t -> (string * string) list
  val getAuthorization: 'a t -> Parser.authorization option
  val getProxyAuthorization: 'a t -> Parser.authorization option
  val getRetryAfter: 'a t -> Parser.retry_after option
  val expectsContinue: 'a t -> bool
  val acceptsByteRanges: 'a t -> bool

  (* Conditional and byte-range evaluation. *)
  val evaluatePreconditions:
    'a t
    -> {etag: entity_tag option, lastModified: Date.date option}
    -> precondition
  val resolveRanges: int -> (Int64.int * Int64.int) list -> range_selection

  (* Response construction and modification. *)
  val makeResponse: int -> string -> Word8Vector.vector -> response
  val response200: Word8Vector.vector -> response
  val response201: Word8Vector.vector -> response
  val response204: unit -> response
  val response206: Word8Vector.vector -> response
  val response301: Word8Vector.vector -> response
  val response302: Word8Vector.vector -> response
  val response304: unit -> response
  val response400: Word8Vector.vector -> response
  val response401: Word8Vector.vector -> response
  val response403: Word8Vector.vector -> response
  val response404: Word8Vector.vector -> response
  val response405: Word8Vector.vector -> response
  val response408: Word8Vector.vector -> response
  val response411: Word8Vector.vector -> response
  val response412: Word8Vector.vector -> response
  val response413: Word8Vector.vector -> response
  val response414: Word8Vector.vector -> response
  val response416: Word8Vector.vector -> response
  val response417: Word8Vector.vector -> response
  val response500: Word8Vector.vector -> response
  val response501: Word8Vector.vector -> response
  val response503: Word8Vector.vector -> response
  val response505: Word8Vector.vector -> response
  val addResponseHeader: string -> string -> response -> response
  val setResponseHeader: string -> string -> response -> response
  val removeResponseHeader: string -> response -> response
  val withBody: Word8Vector.vector -> response -> response
  val setResponseStatus: int -> string -> response -> response
  val responseStatus: response -> int
  val responseHeader: string -> response -> string option
  val responseBody: response -> Word8Vector.vector
  val suppressBodyForHead: Method.t -> response -> response
end
