val ins = TextIO.openIn "field-names.csv"

(* Ignore first line *)
val () = ignore (TextIO.inputLine ins)

fun headerToDatatype (header: string) : string =
  if header = "*" then "Wildcard"
  else String.map (fn ch => if ch = #"-" then #"_" else ch) header
fun collectHeaders acc ins =
  case TextIO.inputLine ins of
    SOME line =>
      if String.isPrefix " " line then
        collectHeaders acc ins
      else
        let
          val fields = String.tokens (fn ch => ch = #",") line
          val header = List.hd fields
          val headerType = String.map Char.toLower (List.nth (fields, 1))
          val acc = (header, headerType) :: acc
        in
          collectHeaders acc ins
        end
  | NONE => acc
val headers = collectHeaders [] ins

val out = TextIO.openOut "src/header-names.sml"
fun writeDatatypes [] = ()
  | writeDatatypes [(h, _)] =
      TextIO.output (out, headerToDatatype h ^ "\n")
  | writeDatatypes ((h, _) :: rest) =
      (TextIO.output (out, headerToDatatype h ^ "\n| "); writeDatatypes rest)
val () = TextIO.output (out, "structure Headers = struct\ndatatype t = \n")
val () = TextIO.output (out, "(* Permanent fields *)\n")
val () = writeDatatypes (List.filter (fn (_, ty) => ty = "permanent") headers)
val () = TextIO.output (out, "(* Provisional fields *)\n| ")
val () = writeDatatypes (List.filter (fn (_, ty) => ty = "provisional") headers)
val () = TextIO.output (out, "(* Deprecated fields *)\n| ")
val () = writeDatatypes (List.filter (fn (_, ty) => ty = "deprecated") headers)
val () = TextIO.output (out, "(* Obsoleted fields *)\n| ")
val () = writeDatatypes (List.filter (fn (_, ty) => ty = "obsoleted") headers)
val () = TextIO.output (out, "| Other\n")
fun writeShow headers =
  let
    fun go (h, _) =
      TextIO.output
        ( out
        , headerToDatatype h ^ " => \"" ^ String.map Char.toLower h ^ "\"\n | "
        )
  in
    TextIO.output (out, "val show = fn\n");
    List.app go headers;
    TextIO.output (out, "Other => \"other\"")
  end
fun writeMinSizes headers =
  let
    fun writeStringChecking [] = TextIO.output (out, "Other\n")
      | writeStringChecking ((s, _) :: rest) =
          ( TextIO.output
              ( out
              , "if Span.equalString buf span \"" ^ String.map Char.toLower s
                ^ "\" then " ^ headerToDatatype s ^ "\nelse "
              )
          ; writeStringChecking rest
          )
    val minSize =
      List.foldl
        (fn ((header, _), acc) =>
           if acc = 0 then String.size header
           else Int.min (String.size header, acc)) 0 headers
    val (found, notFound) =
      List.partition (fn (header, _) => String.size header = minSize) headers
  in
    if minSize = 0 then
      TextIO.output (out, "| _ => Other\n")
    else
      ( TextIO.output (out, Int.toString minSize ^ " =>\n")
      ; writeStringChecking found
      ; if List.length notFound = 0 then () else TextIO.output (out, "| ")
      ; writeMinSizes notFound
      )
  end
val () = writeShow headers
val () = TextIO.output
  (out, "\nfun fromSpan buf (span : Span.t) = case #len span of\n")
val () = writeMinSizes headers
val () = TextIO.output (out, "end\n")
val () = TextIO.closeOut out
