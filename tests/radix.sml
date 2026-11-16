open Generic UnitTest

fun pack string =
  let
    val buffer = Word8Array.array (String.size string, 0w0)
    val () = Byte.packString (buffer, 0, Substring.full string)
  in
    buffer
  end

fun isNone NONE = true
  | isNone (SOME _) = false

val () =
  unitTests (* ----------------------------------------------- *)
    (title "Radix compresses shared prefixes")
    (test (fn () =>
       let
         val tree: int Radix.t = Radix.create ()
         val () = Radix.insert tree "foo" 1
         val () = Radix.insert tree "foobar" 2
         val () = Radix.insert tree "footer" 3
       in
         thatEq int {expect = 1, actual = valOf (Radix.findString tree "foo")};
         thatEq int
           {expect = 2, actual = valOf (Radix.findString tree "foobar")};
         thatEq int
           {expect = 3, actual = valOf (Radix.findString tree "footer")};
         thatEq bool
           {expect = true, actual = isNone (Radix.findString tree "fo")};
         thatEq int {expect = 3, actual = Radix.size tree}
       end)) (* ----------------------------------------------- *)
    (title "Radix splits a node when a route is inserted later")
    (test (fn () =>
       let
         val tree: int Radix.t = Radix.create ()
         val () = Radix.insert tree "foo" 1
         val () = Radix.insert tree "foobar" 2
         val () = Radix.insert tree "first" 3
         val () = Radix.insert tree "f" 4
       in
         thatEq int {expect = 1, actual = valOf (Radix.findString tree "foo")};
         thatEq int
           {expect = 2, actual = valOf (Radix.findString tree "foobar")};
         thatEq int {expect = 3, actual = valOf (Radix.findString tree "first")};
         thatEq int {expect = 4, actual = valOf (Radix.findString tree "f")};
         thatEq bool
           {expect = true, actual = isNone (Radix.findString tree "fi")}
       end)) (* ----------------------------------------------- *)
    (title "Radix compresses after deletion")
    (test (fn () =>
       let
         val tree: int Radix.t = Radix.create ()
         val () = Radix.insert tree "foo" 1
         val () = Radix.insert tree "foobar" 2
         val () = Radix.insert tree "footer" 3
         val () = Radix.insert tree "first" 4
         val removed = Radix.remove tree "foo"
         val () = thatEq int {expect = 1, actual = valOf removed}
         val () = thatEq bool
           {expect = true, actual = isNone (Radix.findString tree "foo")}
         val () = thatEq int
           {expect = 2, actual = valOf (Radix.findString tree "foobar")}
         val () = thatEq int
           {expect = 3, actual = valOf (Radix.findString tree "footer")}
         val () = thatEq int
           {expect = 4, actual = valOf (Radix.findString tree "first")}
         val _ = Radix.remove tree "foobar"
         val _ = Radix.remove tree "footer"
         val () = thatEq int
           {expect = 4, actual = valOf (Radix.findString tree "first")}
         val () = Radix.insert tree "fizz" 5
       in
         thatEq int {expect = 5, actual = valOf (Radix.findString tree "fizz")};
         thatEq int {expect = 4, actual = valOf (Radix.findString tree "first")};
         thatEq int {expect = 2, actual = Radix.size tree};
         thatEq bool
           {expect = true, actual = isNone (Radix.findString tree "foo")}
       end)) (* ----------------------------------------------- *)
    (title "Radix inserts spans from a path string")
    (test (fn () =>
       let
         val tree: int Radix.t = Radix.create ()
         val path = "prefix/api/users/42suffix"
         val () = Radix.insertSpan tree {text = path, start = 6, len = 13} 1
         val () = Radix.insertSpan tree {text = path, start = 6, len = 4} 2
       in
         thatEq int
           {expect = 1, actual = valOf (Radix.findString tree "/api/users/42")};
         thatEq int {expect = 2, actual = valOf (Radix.findString tree "/api")};
         thatEq int {expect = 2, actual = Radix.size tree};
         thatEq bool
           {expect = true, actual = isNone (Radix.findString tree "/apix")}
       end)) (* ----------------------------------------------- *)
    (title "Radix finds routes in a byte buffer span")
    (test (fn () =>
       let
         val tree: int Radix.t = Radix.create ()
         val () = Radix.insert tree "/api" 1
         val () = Radix.insert tree "/api/user" 2
         val () = Radix.insert tree "/api/users" 3
         val () = Radix.insert tree "/api/users/42" 4
         val buffer = pack "xx/api/users/42yy"
         val span = {offset = 2, len = 13}
       in
         thatEq int {expect = 4, actual = valOf (Radix.find tree buffer span)};
         thatEq int
           { expect = 3
           , actual = valOf (Radix.find tree buffer {offset = 2, len = 10})
           };
         thatEq bool
           { expect = true
           , actual = isNone (Radix.find tree buffer {offset = 2, len = 8})
           }
       end)) (* ----------------------------------------------- *)
    (title "Radix handles the empty key and clear")
    (test (fn () =>
       let
         val tree: int Radix.t = Radix.create ()
         val () = Radix.insert tree "" 1
         val () = Radix.insert tree "foo" 2
         val () = thatEq int
           {expect = 1, actual = valOf (Radix.findString tree "")}
         val () = thatEq int {expect = 2, actual = Radix.size tree}
         val () = Radix.clear tree
       in
         thatEq int {expect = 0, actual = Radix.size tree};
         thatEq bool {expect = true, actual = isNone (Radix.findString tree "")};
         thatEq bool
           {expect = true, actual = isNone (Radix.findString tree "foo")}
       end)) $
