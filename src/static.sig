signature STATIC_STRUCTS =
sig
  structure Server: SERVER
  structure BinIO: BIN_IO
  structure Posix: POSIX
end

signature STATIC =
sig
  type request
  type response_writer
  type handler = request -> response_writer -> unit
  type middleware = handler -> handler

  (* Serves files below [root].  The path may be relative and is resolved
     when the middleware is created.  Each handler returned by [middleware]
     owns reusable path and read buffers, so it must not be shared by
     concurrently running connections. *)
  val middleware: string -> middleware

  (* Alias for [middleware]. *)
  val serve: string -> middleware
end
