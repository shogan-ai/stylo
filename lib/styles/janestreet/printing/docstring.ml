open Document
open Document.Utils
open Ocaml_syntax
open Parsetree
open Jst_odoc_parser

let striped_lines s =
  let strip s =
    let is_ws = function
      | ' ' | '\t' | '\r' | '\n' -> true
      | _ -> false
    in
    let loop_until_non_ws ~stop_at ~dir s =
      let first, next_idx, past_end =
        match dir with
        | `From_start -> 0, succ, (fun i -> i >= stop_at)
        | `From_end -> String.length s - 1, pred, (fun i -> i < stop_at)
      in
      let rec aux i =
        if not (past_end i) && is_ws (String.get s i)
        then aux (next_idx i)
        else i
      in
      aux first
    in
    let end_ = loop_until_non_ws ~stop_at:0 ~dir:`From_end s in
    let start = loop_until_non_ws ~stop_at:end_ ~dir:`From_start s in
    String.sub s start (end_ - start + 1)
  in
  String.split_on_char '\n' s
  |> Std.List.drop_while (( = ) "")
  |> List.rev_map strip
  |> Std.List.drop_while (( = ) "")
  |> List.rev
;;

module Odoc = struct
  let process_ocaml_block : (string -> t option) ref =
    ref (fun _ -> failwith "Odoc.process_ocaml_block: use before init")
  ;;

  open Odoc_parser.Ast
  module Loc = Odoc_parser.Loc

  let located f e = f e.Loc.value

  let escape_lone_brackets s =
    let rec find_unmatched acc i =
      if i >= String.length s
      then List.rev acc
      else
        let acc =
          match s.[i] with
          | '[' -> (`Open, i) :: acc
          | ']' ->
            (match acc with
             | (`Open, _) :: acc -> acc
             | _ -> (`Close, i) :: acc)
          | _ -> acc
        in
        find_unmatched acc (i + 1)
    in
    let to_escape = find_unmatched [] 0 in
    match to_escape with
    | [] -> s (* nothing to do *)
    | _ ->
      let buf = Buffer.create (String.length s + List.length to_escape) in
      let last_unmatched_pos =
        List.fold_left
          (fun start_pos (_, end_pos) ->
            let len = end_pos - start_pos in
            Buffer.add_substring buf s start_pos len;
            Buffer.add_char buf '\\';
            end_pos)
          0
          to_escape
      in
      Buffer.add_substring
        buf
        s
        last_unmatched_pos
        (String.length s - last_unmatched_pos);
      Buffer.contents buf
  ;;

  let code_span s =
    (* FIXME: necessarily on one line then? *)
    string "[" ^^ string (escape_lone_brackets s) ^^ string "]"
  ;;

  let math_span s = group (string "{m" ^/^ string s ^^ string "}")

  let raw_markup target s =
    string "{%"
    ^^ optional (fun t -> string (t ^ ":")) target
    ^^ fancy_string s
    ^^ string "%}"
  ;;

  type inline_no_space =
    [ `Word of string
    | `Code_span of string
    | `Raw_markup of string option * string
    | `Styled of style * inline_element with_location list
    | `Reference of
      reference_kind * string with_location * inline_element with_location list
    | `Link of string * inline_element with_location list
    | `Math_span of string (** @since 2.0.0 *)
    ]

  let don't_break_before : inline_no_space -> bool = function
    | `Word ("-" | "+") -> true (* would start a list if at BOL *)
    | `Word w when w <> "" ->
      (* likewise, though partly jst specific *)
      let len = String.length w in
      let alpha_num = function
        | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' -> true
        | _ -> false
      in
      let digit = function
        | '0' .. '9' -> true
        | _ -> false
      in
      (match String.get w 0, String.get w (len - 1) with
       | '(', ')' | '[', ']' ->
         let pred = if len - 2 = 1 then alpha_num else digit in
         String.for_all pred (String.sub w 1 (len - 2))
       | _, (')' | '.') ->
         let pred = if len - 1 = 1 then alpha_num else digit in
         String.for_all pred (String.sub w 0 (len - 1))
       | _ -> false)
    | _ -> false
  ;; (* TODO: improve? *)

  let split_on_space (lst : inline_element with_location list) =
    let rec aux = function
      | [] -> [], []
      | { Loc.value = `Space _; _ } :: rest ->
        let g, gs = aux rest in
        [], g :: gs
      | { Loc.value =
            (`Word _
             | `Code_span _
             | `Raw_markup _
             | `Styled _
             | `Reference _
             | `Link _
             | `Math_span _) as elt
        ; _
        }
        :: rest ->
        let g, gs = aux rest in
        elt :: g, gs
    in
    let fst_group, groups = aux lst in
    fst_group :: groups
  ;;

  let rec inline_elements elts =
    match split_on_space elts with
    | [] -> empty
    | groups ->
      let spaced_groups = List.filter (( <> ) []) groups in
      let doc_of_group elts =
        List.fold_left (fun acc elt -> acc ^^ inline_no_space elt) empty elts
      in
      let regroup acc elts =
        let doc = doc_of_group elts in
        match acc with
        | [] -> [ doc ]
        | prev :: tl ->
          if don't_break_before (List.hd elts)
          then (prev ^^ nbsp ^^ doc) :: tl
          else (break 1 ^^ doc) :: acc
      in
      let rev_groups = List.fold_left regroup [] spaced_groups in
      List.fold_left (fun acc g -> group g ^^ acc) empty rev_groups

  and inline_no_space : inline_no_space -> _ = function
    | `Word s -> string s
    | `Code_span cs -> code_span cs
    | `Math_span ms -> math_span ms
    | `Reference (kind, ref, alt) -> reference kind ref alt
    | `Link (url, alt) -> link url alt
    | `Styled (style, elts) -> styled style elts
    | `Raw_markup (markup_target, s) -> raw_markup markup_target s

  and link url alt =
    let url = string "{:" ^^ string url ^^ string "}" in
    group
      (match alt with
       | [] -> url
       | elts -> string "{" ^^ url ^^ inline_elements elts ^^ string "}")

  and styled style text =
    let text = inline_elements text in
    let style =
      match style with
      | `Bold -> "b"
      | `Italic -> "i"
      | `Emphasis -> "e"
      | `Superscript -> "^"
      | `Subscript -> "_"
    in
    group (string "{" ^^ string style ^/^ text ^^ string "}")

  and reference kind ref alt =
    let ref = string "{!" ^^ string (Loc.value ref) ^^ string "}" in
    group
      (match kind with
       | `Simple -> ref
       | `With_text ->
         let text = inline_elements alt in
         string "{" ^^ ref ^^ text ^^ string "}")
  ;;

  let cb_meta_lang (lang, _metadata) = Loc.value lang

  let maybe_ocaml_code_block meta_opt content =
    let is_ocaml =
      Option.map cb_meta_lang meta_opt
      |> Option.value ~default:"ocaml"
      |> String.lowercase_ascii
      |> ( = ) "ocaml"
    in
    let source = Loc.value content in
    if is_ocaml then !process_ocaml_block source else None
  ;;

  let possibly_multiline_verbatim_string (loc : Loc.span) s =
    let multiline = loc.start.line < loc.end_.line in
    if not multiline
    then break 1, fancy_string s
    else
      (* HACK: adding a \n in [s] means we bypass the printing engine and that
         line doesn't get indented. *) empty, fancy_string ("\n" ^ s)
  ;;

  let indented_lines s =
    String.split_on_char '\n' s |> separate_map hardline string
  ;;

  let code_block (meta_opt, content) =
    let meta = (* FIXME: tags! *)
      optional (fun meta -> string ("@" ^ cb_meta_lang meta)) meta_opt
    in
    let content =
      match maybe_ocaml_code_block meta_opt content with
      | Some res -> res
      | None -> indented_lines (Loc.value content)
    in
    group (string "{" ^^ meta ^^ string "[")
    ^/^ nest 2 (group content)
    ^/^ group (string "]" ^^ string "}")
  ;;

  let verbatim ~loc s =
    let break, s = possibly_multiline_verbatim_string loc s in
    group (string "{v" ^^ break ^^ s ^/^ string "v}")
  ;;

  let modules lst =
    group
      (string "{!modules:"
       ^^ break 0
       ^^ nest 2 (separate_map (break 1) (located string) lst)
       ^^ string "}")
  ;;

  let math_block s =
    let content = separate_map hardline string (striped_lines s) in
    group (string "{math" ^/^ nest 2 content ^^ break 0 ^^ string "}")
  ;;

  (* Not recognized by jst custom parser. *)
  (* {[
       let media ref_kind href alt kind =
         let media_ref =
           let kind =
             match kind with
             | `Audio -> "audio"
             | `Video -> "video"
             | `Image -> "image"
           in
           let href =
             match Loc.value href with
             | `Reference s -> string "!" ^^ break 0 ^^ string s
             | `Link s -> string ":" ^^ break 0 ^^ string s
           in
           group (string "{" ^^ string kind ^^ href ^^ string "}")
         in
         match ref_kind with
         | `Simple -> media_ref
         | `With_text ->
           group (string "{" ^^ media_ref ^^ string alt ^^ string "}")
       ;;
     ]} *)

  let blank_line_in_source_between elt1 elt2 =
    (Loc.location elt2).start.line > (Loc.location elt1).end_.line + 1
  ;;

  let extra_spacing_between elt1 elt2 =
    match Loc.value elt1, Loc.value elt2 with
    | `Tag _, `Tag _ -> false
    (* Whether a list is separated from the paragraph introducing it is up to
       the author. *)
    | `Paragraph _, `List _ -> blank_line_in_source_between elt1 elt2
    (* Likewise for a tag such as [@inline] following text. *)
    | `Paragraph _, `Tag _ -> blank_line_in_source_between elt1 elt2
    | (`Heading _ | `Tag _), _
    | _, (`Heading _ | `Tag _)
    | `List (_, _, _), _
    | `Paragraph _, `Paragraph _ -> true
    | _ -> false
  ;;

  type belt = block_element with_location

  let really_heavy = function
    | `List (_, `Light, _) -> false
    | `List (_, _, items) ->
      let rec needs_blank_line = function
        | [] | [ _ ] -> false
        | head :: (next :: _ as tail) ->
          extra_spacing_between (head :> belt) (next :> belt)
          || needs_blank_line tail
      in
      List.exists needs_blank_line items
  ;;

  let rec nestable_block_elements = function
    | [] -> empty
    | [ elt ] -> nestable_block_element elt
    | elt :: ((next :: _) as elts) ->
      let spacing =
        if extra_spacing_between (elt :> belt) (next :> belt)
        then softline
        else empty
      in
      nestable_block_element elt
      ^^ hardline
      ^^ spacing
      ^^ nestable_block_elements elts

  and nestable_block_element elt =
    match Loc.value elt with
    | `Paragraph text -> inline_elements text
    | `Code_block cb -> code_block cb
    | `Verbatim vb -> verbatim ~loc:(Loc.location elt) vb
    | `Modules mods -> modules mods
    | `List (kind, _, elts) as list ->
      if really_heavy list then heavy_list kind elts else light_list kind elts
    | `Math_block mb ->
      math_block
        mb
        (* (* Part of upstream's odoc, but not janestreet's odoc. *)
           {v
             | `Table ((rows, align), `Heavy) -> heavy_table rows align
             | `Table ((rows, align), `Light) -> light_table rows align
             | `Media (kind, href, alt, media_kind) ->
               media kind href alt media_kind
           v} *)

  and heavy_list kind elts =
    let kind, item =
      match kind with
      | `Ordered _ -> "ol", string "{li" (* should this become "{+"? meh. *)
      | `Unordered -> "ul", string "{-"
    in
    let pp_elt e =
      group (item ^/^ nest 2 (nestable_block_elements e) ^^ string "}")
    in
    group
      (string "{"
       ^^ string kind
       ^/^ nest 1 (separate_map (break 1) pp_elt elts)
       ^^ string "}")

  and light_list kind elts =
    let bullet item_num =
      match kind with
      | `Unordered -> "-"
      | `Ordered None -> "+"
      | `Ordered (Some (punct, num, _spacious)) ->
        let letter i = Char.chr (Char.code 'a' + i) in
        let num =
          match num with
          | `Number _ -> `Number (item_num + 1)
          | `Lower_case _ -> `Lower_case (letter item_num)
          | `Upper_case _ ->
            `Upper_case (Char.uppercase_ascii (letter item_num))
        in
        print_list_number punct num
    in
    let pp_elt i elt =
      let bullet = bullet i in
      (* TODO: precompute bullets for the whole list, so spacing stays the same
         when we go from "9." to "10." *)
      let indent = String.length bullet + 1 in
      let elt = nestable_block_elements elt in
      group (string (bullet ^ " ") ^^ nest indent elt)
    in
    let sep =
      match kind with
      | `Ordered (Some (_, _, true)) -> hardline ^^ hardline
      | _ -> hardline
    in
    List.mapi pp_elt elts |> separate sep
  ;;

  (* Not recognized by jst custom parser. *)
  (* {v
       and heavy_table rows _align_infos_opt =
         let pp_cell (elts, kind) =
           let kind =
             match kind with
             | `Header -> "th"
             | `Data -> "td"
           in
           group
             (string "{"
              ^^ string kind
              ^/^ nest 2 (nestable_block_elements elts)
              ^^ string "}")
         in
         let pp_row cells =
           group
             (string "{tr"
              ^/^ nest 2 (separate_map (break 1) pp_cell cells)
              ^^ string "}")
         in
         group
           (string "{table"
            ^/^ nest 2 (separate_map hardline pp_row rows)
            ^^ string "}")

       and light_table rows align_info_opt =
         (* TODO: keep the light syntax once vertical alignment is implemented.
            In the meantime, normalize to heavy syntax. *)
         heavy_table rows align_info_opt
     v} *)

  let internal_tag = function
    | `Canonical sloc -> string "@canonical" ^/^ located string sloc
    | `Inline -> string "@inline"
    | `Open -> string "@open"
    | `Closed -> string "@closed"
    | `Hidden -> string "@hidden"
    | `Children_order order ->
      string "@children_order" ^/^ nestable_block_elements order
    | `Toc_status status ->
      string "@toc_status" ^/^ nestable_block_elements status
    | `Order_category _nestable_block_elem_loc_list -> string "TODO"
    | `Short_title _nestable_block_elem_loc_list -> string "TODO"
  ;;

  let ocamldoc_tag = function
    | `Author s -> group (string "@author" ^/^ string s)
    | `Deprecated text -> string "@deprecated" ^/^ nestable_block_elements text
    | `Param (id, text) ->
      group (string "@param" ^/^ string id) ^/^ nestable_block_elements text
    | `Raise (exc, text) ->
      group (string "@raise" ^/^ string exc) ^/^ nestable_block_elements text
    | `Return text -> string "@return" ^/^ nestable_block_elements text
    | `See (kind, ref, text) ->
      let ref =
        let left, right =
          match kind with
          | `Url -> "<", ">"
          | `File -> "'", "'"
          | `Document -> "\"", "\""
        in
        group (string left ^^ string ref ^^ string right)
      in
      group (string "@see" ^/^ ref) ^/^ nestable_block_elements text
    | `Since s -> string "@since" ^/^ string s
    | `Before (version, text) ->
      group (string "@before" ^/^ string version)
      ^/^ nestable_block_elements text
    | `Version s -> string "@version" ^/^ string s
  ;;

  let tag t =
    group
      (match t with
       | #ocamldoc_tag as ot -> ocamldoc_tag ot
       | #internal_tag as it -> internal_tag it)
  ;;

  let heading (lvl, lbl, elems) =
    group
      (string "{"
       ^^ string (string_of_int lvl)
       ^^ optional (fun lbl -> string ":" ^^ string lbl) lbl
       ^/^ inline_elements elems
       ^^ string "}")
  ;;

  let block_element elt =
    match Loc.value elt with
    | `Heading hd -> heading hd
    | `Tag t -> tag t
    | #nestable_block_element as nbe ->
      nestable_block_element Loc.(at (location elt) nbe)
  ;;

  let pp_ast elts =
    let rec aux = function
      | [] -> empty
      | [ elt ] -> block_element elt
      | elt :: ((next :: _) as elts) ->
        let spacing =
          if extra_spacing_between elt next then softline else empty
        in
        block_element elt ^^ hardline ^^ spacing ^^ aux elts
    in
    aux elts
  ;;

  let try_parse ~start_pos:location text =
    let res = Odoc_parser.parse_comment ~location ~text in
    match Odoc_parser.warnings res with
    | [] -> Some (Odoc_parser.ast res)
    | _ -> None
  ;;
end

type comment_kind =
  | Verbatim of
      { opening : string
      ; content : string
      }
  | Cinaps of
      { opening : string
      ; content : string
      ; closing : string
      }
  | Markup of
      { opening : string
      ; content : string
      }

let is_ws = function
  | ' ' | '\t' | '\n' -> true
  | _ -> false
;;

let (.%[]) s i = String.get s i

let cinaps text =
  let opening = "(*$" in
  if text.%[String.length text - 1] = '$'
  then
    let closing = "$*)" in
    let content = String.sub text 2 (String.length text - 3) in
    Cinaps { opening; content; closing }
  else
    let closing = "*)" in
    let content = String.sub text 2 (String.length text - 2) in
    Cinaps { opening; content; closing }
;;

let categorize kind content =
  let default_opening =
    match kind with
    | `Docstring -> "(**"
    | `Regular_comment -> "(*"
  in
  if String.for_all (( = ) '*') content
  then Verbatim { opening = "(*"; content }
  else if String.for_all is_ws content
  then
    (* Collapse to a single space. *)
    Verbatim { opening = default_opening; content = " " }
  else if kind = `Regular_comment && content.%[0] = '='
  then
    let content = String.sub content 1 (String.length content - 1) in
    Verbatim { opening = "(*="; content }
  else if content.%[0] = '$'
  then (
    if String.length content >= 2 && is_ws content.%[1]
    then cinaps content
    else Verbatim { opening = default_opening; content })
  else if kind = `Docstring && content = "/*"
  then Verbatim { opening = default_opening; content }
  else
    let opening, content =
      if kind = `Regular_comment && content.%[0] = '_'
      then
        let pos =
          if String.length content >= 2 && is_ws content.%[1] then 2 else 1
        in
        "(*_", String.sub content pos (String.length content - pos)
      else default_opening, content
    in
    Markup { opening; content }
;;

let print_verbatim opening content closing =
  string opening ^^ fancy_string content ^^ string closing
;;

let print_doc opening ?(indent = String.length opening + 1) doc closing =
  (* FIXME: pass opening as Preceeding... *)
  string (opening ^ " ")
  ^^ nest indent (doc ^^ group (break 1 ^^ string closing))
;;

let as_odoc_markup_if_no_warnings ~id ~kind ~(start_pos : Lexing.position) text
  =
  let doc =
    match categorize kind text with
    | Verbatim { opening; content } -> print_verbatim opening content "*)"
    | Cinaps { opening; content; closing } ->
      (match !Odoc.process_ocaml_block content with
       | Some doc -> print_doc opening doc closing
       | None -> print_verbatim (opening ^ " ") content closing)
    | Markup { opening; content } ->
      let indent = String.length opening + 1 in
      let start_pos =
        { start_pos with pos_cnum = start_pos.pos_cnum + indent - 1 }
      in
      match Odoc.try_parse ~start_pos content with
      | None -> print_verbatim opening content "*)"
      | Some ast -> print_doc opening (Odoc.pp_ast ast) "*)"
  in
  as_comment ~id (group doc)
;;

let docstring ~id ~start_pos txt =
  as_odoc_markup_if_no_warnings ~kind:`Docstring ~id ~start_pos txt
;;

let pp (Docstring { id; text; start_pos }) = docstring ~id ~start_pos text
let pp_floating s = softline ^^ pp s ^^ softline

let pp_pre ds =
  (* We control comments between a docstring and the item it attaches to. The
     flush hint allows us to lay it out like we do the docstring; otherwise it
     might be inserted deeper in the document tree and break grouping. *)
  let _, pre_flush_hint =
    flush_comments
      ~pull_preceeding_comments:false
      ~ws_before:softest_line
      ~ws_after:empty
  in
  softline ^^ softline ^^ pp ds ^^ pre_flush_hint
;;

let attach
  ?(possibly_ambiguous = true)
  ?(extra_nest = Fun.id)
  ?(text = [])
  ?pre_doc
  ?post_doc
  t
  =
  extra_nest
    ((match text with
      | [] -> empty
      | text ->
        softline
        ^^ softline
        ^^ separate_map (break 1) pp text
        ^^ softline
        ^^ softline)
     ^^ optional pp_pre pre_doc)
  ^?/^
  match post_doc with
  | None -> t
  | Some s ->
    group (t ^^ softest_break ^^ extra_nest (pp s))
    ^^ if possibly_ambiguous then softline else empty
;;
