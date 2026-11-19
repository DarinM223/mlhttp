signature STATIC =
sig
  type request
  type response_writer
  type handler = request -> response_writer -> unit
  type middleware = handler -> handler

  (* Serves files below [root].  The path may be relative and is resolved
     when the middleware is created. *)
  val middleware: string -> middleware

  (* Alias for [middleware]. *)
  val serve: string -> middleware
end
