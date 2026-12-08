signature SERVER =
sig
  (* Transport socket type. *)
  type 'a sock

  (* Connection state. *)
  type 'a t

  (* Writable response used by handlers. *)
  type response_writer

  type request =
    { method: Method.t
    , target: string
    , version: Version.t
    , headers: (Headers.t * string) array
    , body: Word8Vector.vector
    }

  type handler = request -> response_writer -> unit

  type middleware = handler -> handler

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
  val handleConnection: 'a t -> handler -> unit
  val handleConnectionRouter: 'a t
                              -> (request, response_writer -> unit) Router.t
                              -> unit
  val routeRequest: (request, response_writer -> unit) Router.t
                    -> request
                    -> response_writer
                    -> unit

  (* Streaming and in-memory responses. *)
  val makeWriter: (Word8VectorSlice.slice -> unit)
                  -> (Word8ArraySlice.slice -> unit)
                  -> Method.t
                  -> Version.t
                  -> response_writer
  val makeResponseWriter: 'a t -> request -> response_writer
  val writeResponseHeaders: response_writer -> unit
  val writeResponseBodyVec: response_writer -> Word8VectorSlice.slice -> unit
  val writeResponseBodyArr: response_writer -> Word8ArraySlice.slice -> unit
  val writeResponse: response_writer -> Word8Vector.vector -> unit
  val finishResponse: response_writer -> bool
  val responseSent: response_writer -> bool

  (* Reports whether the writer will drop a body because of a HEAD request, a
     status that cannot carry a body, a failed precondition, or because the
     response has already been prepared or finished. *)
  val bodySuppressed: response_writer -> bool

  (* Marks the response as truncated and forces the connection to close after
     it. Used when a streamed body cannot be completed. *)
  val abortResponse: response_writer -> unit

  val setStatus: response_writer -> int -> string -> unit
  (* Adds the header if it is not present yet, otherwise replaces its value
     and drops any later duplicates.  Use [Headers.Custom] for non-standard
     field names. *)
  val setHeader: response_writer -> Headers.t -> string -> unit
  (* Always appends, so repeated headers such as Set-Cookie can be emitted. *)
  val addHeader: response_writer -> Headers.t -> string -> unit
  val removeHeader: response_writer -> Headers.t -> unit

  (* Middleware helpers. *)
  val applyMiddlewares: middleware list -> middleware
  val routeRequestWith: middleware
                        -> (request, response_writer -> unit) Router.t
                        -> request
                        -> response_writer
                        -> unit
  val handleConnectionWith: 'a t -> middleware -> handler -> unit
  val handleConnectionRouterWith: 'a t
                                  -> middleware
                                  -> (request, response_writer -> unit) Router.t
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
end

signature TO_OUTSTREAM_STRUCTS =
sig
  structure BinPrimIO: PRIM_IO
                       where type vector_slice = Word8VectorSlice.slice
                       where type array_slice = Word8ArraySlice.slice
  structure BinIO:
  sig
    include IMPERATIVE_IO
            where type StreamIO.vector = Word8Vector.vector
            where type StreamIO.elem = Word8.word
            where type StreamIO.reader = BinPrimIO.reader
            where type StreamIO.writer = BinPrimIO.writer
            where type StreamIO.pos = BinPrimIO.pos
    val openIn: string -> instream
    val openOut: string -> outstream
    val openAppend: string -> outstream
  end
  structure Server: SERVER
end

signature TO_OUTSTREAM =
sig
  include TO_OUTSTREAM_STRUCTS
  val toOutstream: int -> Server.response_writer -> BinIO.outstream
end
