structure Method =
struct
  open Method
  val t =
    let
      open Generic
    in
      data'
        (C0' "GET" +` C0' "HEAD" +` C0' "POST" +` C0' "PUT" +` C0' "DELETE" +`
           C0' "CONNECT" +` C0' "OPTIONS" +` C0' "TRACE" +` C0' "PATCH")
        ( fn PATCH => INR ()
           | TRACE => INL (INR ())
           | OPTIONS => INL (INL (INR ()))
           | CONNECT => INL (INL (INL (INR ())))
           | DELETE => INL (INL (INL (INL (INR ()))))
           | PUT => INL (INL (INL (INL (INL (INR ())))))
           | POST => INL (INL (INL (INL (INL (INL (INR ()))))))
           | HEAD => INL (INL (INL (INL (INL (INL (INL (INR ())))))))
           | GET => INL (INL (INL (INL (INL (INL (INL (INL ())))))))
        , fn INR () => PATCH
           | INL (INR ()) => TRACE
           | INL (INL (INR ())) => OPTIONS
           | INL (INL (INL (INR ()))) => CONNECT
           | INL (INL (INL (INL (INR ())))) => DELETE
           | INL (INL (INL (INL (INL (INR ()))))) => PUT
           | INL (INL (INL (INL (INL (INL (INR ())))))) => POST
           | INL (INL (INL (INL (INL (INL (INL (INR ()))))))) => HEAD
           | INL (INL (INL (INL (INL (INL (INL (INL ()))))))) => GET
        )
    end
end

structure Version =
struct
  open Version
  val t =
    let
      open Generic
    in
      data' (C0' "HTTP_1_0" +` C0' "HTTP_1_1")
        ( fn HTTP_1_1 => INR () | HTTP_1_0 => INL ()
        , fn INR () => HTTP_1_1 | INL () => HTTP_1_0
        )
    end
end

structure Server =
struct
  open Server
  val request_status =
    let
      open Generic
    in
      data' (C0' "NeedMore" +` C0' "Continue" +` C0' "Close")
        ( fn Close => INR ()
           | Continue => INL (INR ())
           | NeedMore => INL (INL ())
        , fn INR () => Close
           | INL (INR ()) => Continue
           | INL (INL ()) => NeedMore
        )
    end
end

structure Parser =
struct
  open Parser
  val match_cond =
    let
      open Generic
    in
      data' (C0' "Any" +` C0' "Tags" +` C0' "Empty")
        ( fn Empty => INR () | Tags => INL (INR ()) | Any => INL (INL ())
        , fn INR () => Empty | INL (INR ()) => Tags | INL (INL ()) => Any
        )
    end
end
