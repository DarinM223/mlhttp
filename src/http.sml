structure Method =
struct
  datatype t =
    GET
  | HEAD
  | POST
  | PUT
  | DELETE
  | CONNECT
  | OPTIONS
  | TRACE
  | PATCH
end

structure Version = struct datatype t = HTTP_1_0 | HTTP_1_1 end
