open Generic UnitTest

val () =
  unitTests (* ----------------------------------------------- *)
    (title "Find registered nurse")
    (test (fn () =>
       let
         val test = "hello\n\rworld\n  \t \r\n \r\n\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val result =
           BufferUtils.findRegisteredNurse arr 0 (Word8Array.length arr)
       in
         thatEq int {expect = 17, actual = result}
       end)) (* ----------------------------------------------- *)
    (title "Registered nurse at end")
    (test (fn () =>
       let
         val test = "hello\n\rworld\n  \t \r \n \r\n\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val result =
           BufferUtils.findRegisteredNurse arr 0 (Word8Array.length arr)
       in
         thatEq int {expect = 21, actual = result}
       end)) (* ----------------------------------------------- *)
    (title "~1 if no registered nurse found")
    (test (fn () =>
       let
         val test = "hello\n\rworld\n  \t\r\r \n \r \n \r\t\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val result =
           BufferUtils.findRegisteredNurse arr 0 (Word8Array.length arr)
       in
         thatEq int {expect = ~1, actual = result}
       end)) (* ----------------------------------------------- *)
    (title "Parses basic request line")
    (test (fn () =>
       let
         val test = "GET /foo HTTP/1.0\r\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val ({method, target, version}, pos) = Parser.requestLine arr 0
       in
         thatEq int {expect = String.size test, actual = pos};
         thatEq Method.t {expect = Method.GET, actual = method};
         thatEq Version.t {expect = Version.HTTP_1_0, actual = version};
         thatEq string
           { expect = "/foo"
           , actual =
               (Byte.bytesToString o Word8ArraySlice.vector o Span.toSlice arr)
                 target
           }
       end)) $
