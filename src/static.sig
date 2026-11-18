signature STATIC =
sig
  type request
  type response
  type middleware = (request -> response) -> request -> response

  (* Serves files below [root].  The path may be relative and is resolved
     when the middleware is created. *)
  val middleware: string -> middleware

  (* Alias for [middleware]. *)
  val serve: string -> middleware
end
