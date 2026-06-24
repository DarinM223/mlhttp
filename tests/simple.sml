open Generic UnitTest

val () =
  unitTests (title "Find registered nurse")
    (test (fn () =>
       let
         val test = "hello\n\rworld\n  \t \r\n \r\n\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val result =
           BufferUtils.findRegisteredNurse arr 0 (Word8Array.length arr)
       in
         thatEq int {expect = 17, actual = result}
       end)) (title "Registered nurse at end")
    (test (fn () =>
       let
         val test = "hello\n\rworld\n  \t \r \n \r\n\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val result =
           BufferUtils.findRegisteredNurse arr 0 (Word8Array.length arr)
       in
         thatEq int {expect = 21, actual = result}
       end)) (title "~1 if no registered nurse found")
    (test (fn () =>
       let
         val test = "hello\n\rworld\n  \t\r\r \n \r \n \r\t\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val result =
           BufferUtils.findRegisteredNurse arr 0 (Word8Array.length arr)
       in
         thatEq int {expect = ~1, actual = result}
       end)) $
