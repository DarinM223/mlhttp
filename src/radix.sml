(* A compressed radix tree for HTTP route lookup.

   Labels are stored as spans into immutable strings.  Splitting a node only
   adjusts the spans, so inserting a route does not allocate substrings for
   the parts of a label that are shared with an existing route.  Lookup takes
   a byte array and a span, which is the same representation used by the HTTP
   parser, and does not allocate.

   Children are kept in a sorted array per branching node and looked up with
   a binary search.  Leaf nodes use [NoChildren] and do not allocate an array.
   Insertion and removal shift at most the (small) number of siblings, while
   lookup is O(log children) and does not allocate. *)
structure Radix =
struct
  type label = {text: string, start: int, len: int}

  val emptyLabel: label = {text = "", start = 0, len = 0}

  datatype 'a node =
    Node of {prefix: label ref, children: 'a children ref, value: 'a option ref}
  and 'a children =
    NoChildren
  | Children of {edges: 'a edge array, count: int}
  and 'a edge =
    Edge of {ch: Word8.word, child: 'a node}

  type 'a t = {root: 'a node, size: int ref}

  fun sameWord (a: Word8.word) b =
    Word8.xorb (a, b) = 0w0

  fun labelChar ({text, start, ...}: label) i =
    Byte.charToByte (Unsafe.CharVector.sub (text, start + i))

  fun stringByte (s: string) i =
    Byte.charToByte (Unsafe.CharVector.sub (s, i))

  fun subLabel ({text, start, ...}: label) offset len =
    {text = text, start = start + offset, len = len}

  fun labelFromString text start len = {text = text, start = start, len = len}

  fun labelToString ({text, start, len}: label) =
    if start = 0 andalso len = String.size text then text
    else String.substring (text, start, len)

  (* Joining is only needed when deletion collapses a node into its only
     child.  Keep the zero-copy case for adjacent spans into the same text. *)
  fun joinLabels
    ( a as {text = ta, start = sa, len = la}: label
    , b as {text = tb, start = sb, len = lb}: label
    ) =
    if la = 0 then
      b
    else if lb = 0 then
      a
    else if ta = tb andalso sa + la = sb then
      {text = ta, start = sa, len = la + lb}
    else
      let val text = String.concat [labelToString a, labelToString b]
      in {text = text, start = 0, len = la + lb}
      end

  fun newNode prefix value =
    Node {prefix = ref prefix, children = ref NoChildren, value = ref value}

  fun childCount NoChildren = 0
    | childCount (Children {count, ...}) = count

  fun create () =
    {root = newNode emptyLabel NONE, size = ref 0}

  fun size ({size, ...}: 'a t) = !size

  fun lowerBound (edges: 'a edge array) count ch =
    let
      val lo = ref 0
      val hi = ref count
    in
      while !lo < !hi do
        let
          val mid = (!lo + !hi) div 2
          val Edge {ch = edgeCh, ...} = Unsafe.Array.sub (edges, mid)
        in
          case Word8.compare (edgeCh, ch) of
            LESS => lo := mid + 1
          | _ => hi := mid
        end;
      !lo
    end

  fun findChildIndex (edges: 'a edge array) count ch =
    let
      val lo = ref 0
      val hi = ref count
      val found = ref ~1
    in
      while !found < 0 andalso !lo < !hi do
        let
          val mid = (!lo + !hi) div 2
          val Edge {ch = edgeCh, ...} = Unsafe.Array.sub (edges, mid)
        in
          case Word8.compare (edgeCh, ch) of
            LESS => lo := mid + 1
          | GREATER => hi := mid
          | EQUAL => found := mid
        end;
      !found
    end

  fun growEdges (edges: 'a edge array) count fill =
    let
      val oldLength = Array.length edges
      val newLength = if oldLength = 0 then 2 else oldLength * 2
      val newEdges = Array.array (newLength, fill)
      val i = ref 0
    in
      while !i < count do
        ( Unsafe.Array.update (newEdges, !i, Unsafe.Array.sub (edges, !i))
        ; i := !i + 1
        );
      newEdges
    end

  fun addChild (children: 'a children ref) ch child =
    let
      val edge = Edge {ch = ch, child = child}
    in
      case !children of
        NoChildren =>
          children := Children {edges = Array.array (2, edge), count = 1}
      | Children {edges, count} =>
          let
            val edges =
              if count < Array.length edges then edges
              else growEdges edges count edge
            val index = lowerBound edges count ch
            val i = ref count
          in
            while !i > index do
              ( Unsafe.Array.update (edges, !i, Unsafe.Array.sub
                  (edges, !i - 1))
              ; i := !i - 1
              );
            Unsafe.Array.update (edges, index, edge);
            children := Children {edges = edges, count = count + 1}
          end
    end

  fun findChild (children: 'a children ref) (ch: Word8.word) =
    case !children of
      NoChildren => NONE
    | Children {edges, count} =>
        let val index = findChildIndex edges count ch
        in if index < 0 then NONE else SOME (Unsafe.Array.sub (edges, index))
        end

  fun removeChild (Node {children, ...}) ch =
    case !children of
      NoChildren => ()
    | Children {edges, count} =>
        let
          val index = findChildIndex edges count ch
        in
          if index < 0 then
            ()
          else
            let
              val i = ref index
            in
              while !i < count - 1 do
                ( Unsafe.Array.update (edges, !i, Unsafe.Array.sub
                    (edges, !i + 1))
                ; i := !i + 1
                );
              children
              :=
              (if count = 1 then NoChildren
               else Children {edges = edges, count = count - 1})
            end
        end

  fun isDead (Node {value, children, ...}) =
    (case !value of
       NONE => true
     | SOME _ => false) andalso childCount (!children) = 0

  (* If a node has no value and only one child, absorb that child.  This is
     the inverse of the split performed by insertion. *)
  fun compress (node as Node {prefix, children, value}) =
    if
      (case !value of
         NONE => true
       | SOME _ => false)
    then
      case !children of
        NoChildren =>
          (* This also resets the root after the last key is deleted. *)
          prefix := emptyLabel
      | Children {edges, count} =>
          if count = 0 then
            prefix := emptyLabel
          else if count = 1 then
            let
              val
                Edge
                  { child =
                      Node
                        { prefix = childPrefix
                        , children = childChildren
                        , value = childValue
                        }
                  , ...
                  } = Unsafe.Array.sub (edges, 0)
            in
              prefix := joinLabels (!prefix, !childPrefix);
              children := !childChildren;
              value := !childValue
            end
          else
            ()
    else
      ()

  fun commonLabelString ({text, start, ...}: label) (s: string) pos limit =
    let
      val i = ref 0
    in
      while
        !i < limit
        andalso
        sameWord (Byte.charToByte (Unsafe.CharVector.sub (text, start + !i)))
          (stringByte s (pos + !i))
      do i := !i + 1;
      !i
    end

  fun commonLabels ({text = text1, start = start1, ...}: label)
    ({text = text2, start = start2, ...}: label) pos limit =
    let
      val i = ref 0
    in
      while
        !i < limit
        andalso
        sameWord (Byte.charToByte (Unsafe.CharVector.sub (text1, start1 + !i)))
          (Byte.charToByte (Unsafe.CharVector.sub (text2, start2 + pos + !i)))
      do i := !i + 1;
      !i
    end

  fun commonLabelBuffer ({text, start, ...}: label) (buffer: Word8Array.array)
    pos limit =
    let
      val i = ref 0
    in
      while
        !i < limit
        andalso
        sameWord (Byte.charToByte (Unsafe.CharVector.sub (text, start + !i)))
          (Unsafe.Word8Array.sub (buffer, pos + !i))
      do i := !i + 1;
      !i
    end

  fun insertAt
    (size, node as Node {prefix, children, value}, key: label, pos, result) =
    let
      val lab = !prefix
      val labLen = #len lab
      val keyLen = #len key
      val remaining = keyLen - pos
      val limit = if remaining < labLen then remaining else labLen
      val matched = commonLabels lab key pos limit
    in
      if matched < labLen then
        let
          val parentPrefix = subLabel lab 0 matched
          val childPrefix = subLabel lab matched (labLen - matched)
          val firstCh = labelChar childPrefix 0
          val oldNode = Node
            { prefix = ref childPrefix
            , children = ref (!children)
            , value = ref (!value)
            }
          val nextPos = pos + matched
        in
          prefix := parentPrefix;
          children := NoChildren;
          addChild children firstCh oldNode;
          value := NONE;
          if nextPos = keyLen then
            (value := SOME result; size := !size + 1)
          else
            let
              val newLen = keyLen - nextPos
              val child = newNode (subLabel key nextPos newLen) (SOME result)
            in
              addChild children (labelChar key nextPos) child;
              size := !size + 1
            end
        end
      else if remaining = labLen then
        ( (case !value of
             NONE => size := !size + 1
           | SOME _ => ())
        ; value := SOME result
        )
      else
        let
          val childPos = pos + labLen
          val ch = labelChar key childPos
        in
          case findChild children ch of
            SOME (Edge {child, ...}) =>
              insertAt (size, child, key, childPos, result)
          | NONE =>
              let
                val childLen = keyLen - childPos
                val child =
                  newNode (subLabel key childPos childLen) (SOME result)
              in
                addChild children ch child;
                size := !size + 1
              end
        end
    end

  (* Insert a string key.  The full string becomes the backing text of the
     inserted labels, without copying it. *)
  fun insert ({root, size}: 'a t) key value =
    let val key = labelFromString key 0 (String.size key)
    in insertAt (size, root, key, 0, value)
    end

  (* Insert a route whose key is a span into an immutable path string.  The
     span is stored directly; the path string must outlive the tree. *)
  fun insertSpan ({root, size}: 'a t) (key: label) value =
    insertAt (size, root, key, 0, value)

  fun findString ({root, ...}: 'a t) key =
    let
      fun loop (Node {prefix, children, value, ...}) pos =
        let
          val lab = !prefix
          val labLen = #len lab
          val remaining = String.size key - pos
        in
          if remaining < labLen then
            NONE
          else if commonLabelString lab key pos labLen <> labLen then
            NONE
          else if remaining = labLen then
            !value
          else
            let
              val childPos = pos + labLen
              val ch = stringByte key childPos
            in
              case findChild children ch of
                NONE => NONE
              | SOME (Edge {child, ...}) => loop child childPos
            end
        end
    in
      loop root 0
    end

  fun find ({root, ...}: 'a t) buffer {offset, len} =
    let
      val endPos = offset + len
      fun loop (Node {prefix, children, value, ...}) pos =
        let
          val lab = !prefix
          val labLen = #len lab
          val remaining = endPos - pos
        in
          if remaining < labLen then
            NONE
          else if commonLabelBuffer lab buffer pos labLen <> labLen then
            NONE
          else if remaining = labLen then
            !value
          else
            let
              val childPos = pos + labLen
              val ch = Unsafe.Word8Array.sub (buffer, childPos)
            in
              case findChild children ch of
                NONE => NONE
              | SOME (Edge {child, ...}) => loop child childPos
            end
        end
    in
      loop root offset
    end

  fun deleteAt (size, node as Node {prefix, children, value}, key, pos) =
    let
      val lab = !prefix
      val labLen = #len lab
      val remaining = String.size key - pos
    in
      if remaining < labLen then
        NONE
      else if commonLabelString lab key pos labLen <> labLen then
        NONE
      else if remaining = labLen then
        case !value of
          NONE => NONE
        | SOME old =>
            (value := NONE; size := !size - 1; compress node; SOME old)
      else
        let
          val childPos = pos + labLen
          val ch = stringByte key childPos
        in
          case findChild children ch of
            NONE => NONE
          | SOME (Edge {child, ...}) =>
              case deleteAt (size, child, key, childPos) of
                NONE => NONE
              | SOME old =>
                  ( if isDead child then removeChild node ch else ()
                  ; compress node
                  ; SOME old
                  )
        end
    end

  fun remove ({root, size}: 'a t) key = deleteAt (size, root, key, 0)

  (* Matches a key containing [wildcard] bytes against [text].  A wildcard
     consumes one non-empty run of bytes up to (but not including) the
     [delimiter] byte.  This is how route parameters such as [:id] are stored
     by the router: the whole parameter name is replaced by a single wildcard
     byte, so the compressed labels stay small and parameter extraction does
     not need a second lookup.
  
     Captures are reported through [onCapture state index start len].  The
     caller owns the storage and can grow it when [index] exceeds its current
     capacity.  [captureCount] is advanced for each capture and restored when
     a branch is abandoned.
  
     [accept] is called for a node value after deeper children have been
     tried.  Returning true stops the search.  The callback sees the position
     after the matched node label, which lets the router mount a child router
     at a path prefix.  The search returns false and restores the capture
     count when nothing was accepted. *)
  fun findMatchString ({root, ...}: 'a t) (text: string) (start: int) (len: int)
    (wildcard: Word8.word) (delimiter: Word8.word) (captureCount: int ref)
    (onCapture: 's -> int -> int -> int -> unit)
    (accept: 's -> 'a -> int -> bool) (state: 's) =
    let
      val endPos = start + len
      val initialCount = !captureCount

      fun addCapture pos len =
        let val index = !captureCount
        in onCapture state index pos len; captureCount := index + 1
        end

      fun matchLabel (lab: label) pos =
        let
          val labLen = #len lab
          val i = ref 0
          val p = ref pos
          val ok = ref true
        in
          while !ok andalso !i < labLen do
            let
              val patternByte = labelChar lab (!i)
            in
              if
                sameWord patternByte wildcard
              then
                let
                  val segmentStart = !p
                in
                  while
                    !p < endPos
                    andalso not (sameWord (stringByte text (!p)) delimiter)
                  do p := !p + 1;
                  if !p = segmentStart then
                    ok := false
                  else
                    (addCapture segmentStart (!p - segmentStart); i := !i + 1)
                end
              else if
                !p < endPos andalso sameWord (stringByte text (!p)) patternByte
              then
                (p := !p + 1; i := !i + 1)
              else
                ok := false
            end;
          if !ok then SOME (!p) else NONE
        end

      fun loop (Node {prefix, children, value, ...}) pos =
        let
          val saved = !captureCount
          fun fail () =
            (captureCount := saved; false)
        in
          case matchLabel (!prefix) pos of
            NONE => fail ()
          | SOME pos' =>
              let
                fun acceptValue () =
                  case !value of
                    NONE => fail ()
                  | SOME value =>
                      if accept state value pos' then true else fail ()
                fun tryChildren () =
                  if pos' >= endPos then
                    acceptValue ()
                  else
                    let
                      val ch = stringByte text pos'
                      val afterStatic = !captureCount
                      fun tryWildcard () =
                        let
                          val afterWildcard = !captureCount
                        in
                          case findChild children wildcard of
                            NONE => acceptValue ()
                          | SOME (Edge {child, ...}) =>
                              if loop child pos' then
                                true
                              else
                                (captureCount := afterWildcard; acceptValue ())
                        end
                    in
                      case findChild children ch of
                        NONE => tryWildcard ()
                      | SOME (Edge {child, ...}) =>
                          if loop child pos' then true
                          else (captureCount := afterStatic; tryWildcard ())
                    end
              in
                tryChildren ()
              end
        end

      val result = loop root start
    in
      if result then () else captureCount := initialCount;
      result
    end

  fun clear ({root, size}: 'a t) =
    let val Node {prefix, children, value} = root
    in prefix := emptyLabel; children := NoChildren; value := NONE; size := 0
    end
end
