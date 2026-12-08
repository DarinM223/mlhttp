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
         thatEq string {expect = "/foo", actual = Span.toString arr target}
       end)) (* ----------------------------------------------- *)
    (title "Parses HTTP headers")
    (test (fn () =>
       let
         val test =
           "Host: api.example.com\r\n\
           \User-Agent: Mozilla/5.0 (Windows NT 10.0; Win64; x64)\r\n\
           \Accept: text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8\r\n\
           \Accept-Language: en-US,en;q=0.5\r\n\
           \Accept-Encoding: gzip, deflate, br\r\n\
           \Connection: keep-alive\r\n\
           \If-None-Match: \"W/foo-bar-123456\"\r\n\
           \\r\n"
         val buffer = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (buffer, 0, Substring.full test)
         val pos = 0
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             {expect = Headers.show Headers.Host, actual = Headers.show header}
         val () = thatEq string
           {expect = "api.example.com", actual = Span.toString buffer value}
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             { expect = Headers.show Headers.User_Agent
             , actual = Headers.show header
             }
         val () = thatEq string
           { expect = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"
           , actual = Span.toString buffer value
           }
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             { expect = Headers.show Headers.Accept
             , actual = Headers.show header
             }
         val () = thatEq string
           { expect =
               "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"
           , actual = Span.toString buffer value
           }
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             { expect = Headers.show Headers.Accept_Language
             , actual = Headers.show header
             }
         val () = thatEq string
           {expect = "en-US,en;q=0.5", actual = Span.toString buffer value}
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             { expect = Headers.show Headers.Accept_Encoding
             , actual = Headers.show header
             }
         val () = thatEq string
           {expect = "gzip, deflate, br", actual = Span.toString buffer value}
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             { expect = Headers.show Headers.Connection
             , actual = Headers.show header
             }
         val () = thatEq string
           {expect = "keep-alive", actual = Span.toString buffer value}
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             { expect = Headers.show Headers.If_None_Match
             , actual = Headers.show header
             }
         val () = thatEq string
           { expect = "\"W/foo-bar-123456\""
           , actual = Span.toString buffer value
           }
       in
         thatEq bool {expect = true, actual = Parser.isHeadersEnd buffer pos};
         ignore (Parser.eatCtrlf buffer pos)
       end)) (* ----------------------------------------------- *)
    (title "Parses weird HTTP headers")
    (test (fn () =>
       let
         val test =
           "content-type:application/json\r\n\
           \X-Spaced-Header:     value-with-lots-of-leading-space\r\n\
           \X-Trailing-Space: value-with-trailing-space   \r\n\
           \X-Empty-Header:\r\n\
           \\r\n"
         val buffer = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (buffer, 0, Substring.full test)
         val pos = 0
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             { expect = Headers.show Headers.Content_Type
             , actual = Headers.show header
             }
         val () = thatEq string
           {expect = "application/json", actual = Span.toString buffer value}
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             {expect = Headers.show Headers.Other, actual = Headers.show header}
         val () = thatEq string
           { expect = "value-with-lots-of-leading-space"
           , actual = Span.toString buffer value
           }
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             {expect = Headers.show Headers.Other, actual = Headers.show header}
         val () = thatEq string
           { expect = "value-with-trailing-space"
           , actual = Span.toString buffer value
           }
         val ({header, value, ...}, pos) = Parser.header buffer pos
         val () =
           thatEq string
             {expect = Headers.show Headers.Other, actual = Headers.show header}
         val () = thatEq string
           {expect = "", actual = Span.toString buffer value}
       in
         thatEq bool {expect = true, actual = Parser.isHeadersEnd buffer pos};
         ignore (Parser.eatCtrlf buffer pos)
       end)) (* ----------------------------------------------- *)
    (title "Rejects bad headers")
    (test (fn () =>
       let
         val test = ": value\r\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val () = thatFails (fn () => Parser.header arr 0)
         val test = "X-Header-With Space: value\r\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val () = thatFails (fn () => Parser.header arr 0)
         val test = "X-@Bad#Char$: value\r\n"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val () = thatFails (fn () => Parser.header arr 0)
       in
         ()
       end)) (* ----------------------------------------------- *)
    (title "Parses IMF fixdate")
    (test (fn () =>
       let
         val test = "Sun, 06 Nov 1994 08:49:37 GMT   "
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (date, pos) = Parser.parseDate arr span
       in
         thatEq int {expect = String.size test - 3, actual = pos};
         thatEq string
           {expect = "Sun Nov 06 08:49:37 1994", actual = Date.toString date}
       end)) (* ----------------------------------------------- *)
    (title "Parses RFC 850 date")
    (test (fn () =>
       let
         val test = "Sunday, 06-Nov-94 08:49:37 GMT   "
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (date, pos) = Parser.parseDate arr span
       in
         thatEq int {expect = String.size test - 3, actual = pos};
         thatEq string
           {expect = "Sun Nov 06 08:49:37 1994", actual = Date.toString date}
       end)) (* ----------------------------------------------- *)
    (title "Parses asctime date with one digit day")
    (test (fn () =>
       let
         val test = "Sun Nov  6 08:49:37 1994   "
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (date, pos) = Parser.parseDate arr span
       in
         thatEq int {expect = String.size test - 3, actual = pos};
         thatEq string
           {expect = "Sun Nov 06 08:49:37 1994", actual = Date.toString date}
       end)) (* ----------------------------------------------- *)
    (title "Parses asctime date with two digit day")
    (test (fn () =>
       let
         val test = "Thu Nov 10 08:49:37 1994   "
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (date, pos) = Parser.parseDate arr span
       in
         thatEq int {expect = String.size test - 3, actual = pos};
         thatEq string
           {expect = "Thu Nov 10 08:49:37 1994", actual = Date.toString date}
       end)) (* ----------------------------------------------- *)
    (title "Parses ETag header")
    (test (fn () =>
       let
         val test = "W/\"0815\""
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (weak, etag) = Parser.parseETag arr span
         val () = thatEq bool {expect = true, actual = weak};
         val () = thatEq string
           {expect = "0815", actual = Span.toString arr etag}

         val test = "W/\"\""
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (weak, etag) = Parser.parseETag arr span
         val () = thatEq bool {expect = true, actual = weak};
         val () = thatEq string {expect = "", actual = Span.toString arr etag}

         val test = "\"33a64df551425fcc55e4d42a148795d9f25f89d4\""
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (weak, etag) = Parser.parseETag arr span
         val () = thatEq bool {expect = false, actual = weak};
         val () = thatEq string
           { expect = "33a64df551425fcc55e4d42a148795d9f25f89d4"
           , actual = Span.toString arr etag
           }

         val test = "\"'"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val () = thatFails (fn () => Parser.parseETag arr span)

         val test = "W/\"'''"
         val arr = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (arr, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
       in
         thatFails (fn () => Parser.parseETag arr span)
       end)) (* ----------------------------------------------- *)
    (title "Parses normal If-Match header")
    (test (fn () =>
       let
         val tags = Array.array (100, (false, Span.empty))
         val test =
           "   W/\"0815\"    ,W/\",,\",   \"33a64df551425fcc55e4d42a148795d9f25f89d4\"  "
         val buf = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (buf, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (result, count) = Parser.parseIfMatch buf tags 0 span
       in
         thatEq Parser.match_cond {expect = Parser.Tags, actual = result};
         thatEq int {expect = 3, actual = count}
       end)) (* ----------------------------------------------- *)
    (title "Parses normal Range header")
    (test (fn () =>
       let
         val ranges = Array.array (100, (~1, ~1))
         val test = "bytes=0-499   ,500-,   -200,0-0   "
         val buf = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (buf, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val (valid, count) = Parser.parseRanges buf ranges 0 span
       in
         thatEq bool {expect = true, actual = valid};
         thatEq (list (tuple2 (int, int)))
           { expect = [(0, 499), (500, ~1), (~1, 200), (0, 0)]
           , actual =
               List.map (fn (a, b) => (Int64.toInt a, Int64.toInt b))
                 (ArraySlice.foldr op:: []
                    (ArraySlice.slice (ranges, 0, SOME count)))
           }
       end)) (* ----------------------------------------------- *)
    (title "Parses normal host header")
    (test (fn () =>
       let
         val test = "     example.com:8080 "
         val buf = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (buf, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val result = Parser.parseHost buf span
         val () = thatEq (tuple2 (option (tuple2 (string, option int32)), int))
           {expect = (SOME ("example.com", SOME 8080), 21), actual = result}

         val test = "     example.com "
         val buf = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (buf, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val result = Parser.parseHost buf span
         val () = thatEq (tuple2 (option (tuple2 (string, option int32)), int))
           {expect = (SOME ("example.com", NONE), 16), actual = result}

         val test = "    [2001:db8::1]:443  "
         val buf = Word8Array.array (String.size test, 0w0)
         val () = Byte.packString (buf, 0, Substring.full test)
         val span = {offset = 0, len = String.size test}
         val result = Parser.parseHost buf span
         val () = thatEq (tuple2 (option (tuple2 (string, option int32)), int))
           {expect = (SOME ("2001:db8::1", SOME 443), 21), actual = result}
       in
         ()
       end)) $
