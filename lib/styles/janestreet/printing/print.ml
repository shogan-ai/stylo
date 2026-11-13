open Document
open Document.Utils
module Doc = Docstring
open Ocaml_syntax
open Parsetree
module S = Syntax

(** [hugging ?indent delim] is to be used for closing delimiters (and
    separators) which stick to what precedes them: [(f x)], but also
    [(f x (* cmt *))].

    Comments right before [delim] are flushed just before it, whether the lexer
    attached them to what precedes or to [delim] itself: both print the same,
    which keeps the output stable.

    If they don't fit on the line, they go on the next one, indented by [indent]
    (relative to [delim]'s own indentation), which should be the indentation of
    what precedes [delim]. *)
let hugging ?(indent = 0) delim =
  let _, hint =
    flush_comments
      ~pull_preceeding_comments:true
      ~ws_before:(break 1)
      ~ws_after:empty
  in
  group (nest indent hint ^^ delim)
;;

let parens ?(indent = 1) d =
  group (S.lparen ^^ nest indent d ^^ hugging ~indent S.rparen)
;;

let is_semi = Tokens.is_token ~which:SEMI
let nb_semis = List.fold_left (fun nb t -> if is_semi t then nb + 1 else nb) 0

let rec starts_with tok = function
  | Tokens.{ desc = Token (t, _); _ } :: _ -> t = tok
  | Tokens.{ desc = Comment _; _ } :: rest -> starts_with tok rest
  | _ -> false
;;

let starts_with_pipe = starts_with BAR

let rec pipe_before_child = function
  | [] | Tokens.{ desc = Child_node; _ } :: _ -> false
  | Tokens.{ desc = Token (BAR, _); _ } :: _ -> true
  | _ :: rest -> pipe_before_child rest
;;

(* Whether there's a comment attached to the first of the two children of a
   node, between them. *)
let comment_attached_to_first_child tokens =
  let rec before_first = function
    | [] -> false
    | t :: rest ->
      if Tokens.is_child t then before_second rest else before_first rest
  and before_second = function
    | [] | Tokens.{ desc = Child_node; _ } :: _ -> false
    | Tokens.{ desc = Comment { attachement = Before; _ }; _ } :: _ -> true
    | _ :: rest -> before_second rest
  in
  before_first tokens
;;

(* The alternatives of an or-pattern, separated by [break 1]. [alts] says, for
   each alternative, whether a comment attached to the previous one comes before
   it. Like ocamlformat, such comments split the alternatives into runs, and
   each run fits on one line or has one alternative per line on its own. The
   comments go inside the run they're attached to: if they don't fit on its
   line, they break it. *)
let or_alternatives alts =
  let runs =
    List.fold_left
      (fun runs (cmt_before, doc) ->
        match runs with
        | run :: runs when not cmt_before -> (doc :: run) :: runs
        | _ -> [ doc ] :: runs)
      []
      alts
    |> List.rev_map List.rev
  in
  match runs with
  | [ run ] -> separate (break 1) run
  | _ ->
    let last = List.length runs - 1 in
    List.mapi
      (fun i run ->
        let run = separate (break 1) run in
        if i = last
        then group run
        else (
          let _, hint =
            flush_comments
              ~pull_preceeding_comments:true
              ~ws_before:(break 1)
              ~ws_after:empty
          in
          group (run ^^ nest 2 hint)))
      runs
    |> separate (break 1)
;;

type 'a loc = 'a Location.loc =
  { txt : 'a
  ; loc : Location.t
  }

let stringf fmt = Printf.ksprintf string fmt
let fancy_string fmt = Printf.ksprintf fancy_string fmt

let str_or_op (so : Longident.str_or_op) =
  group
  @@
  match so with
  | Str s -> string s
  | Str_trailing_hash s -> string s ^^ S.hash
  | Op s -> parens (break 1 ^^ string s ^^ break 1)
  | DotOp (op, paren_kind, index_mod, assign) ->
    let index_mod = if index_mod = "" then empty else S.semi ^^ S.dotdot in
    let left, right =
      match paren_kind with
      | Brace -> S.lbrace, S.rbrace
      | Bracket -> S.lbracket, S.rbracket
      | Paren -> S.lparen, S.rparen
    in
    let assign = if assign then S.larrow else empty in
    parens (stringf ".%s" op ^^ left ^^ index_mod ^^ right ^^ assign)
;;

let rec longident (l : Longident.t) =
  let rec aux (l : Longident.t) =
    (* Returns the leftmost chunk, and the rest of the path. *)
    match l.desc with
    | Lident so -> str_or_op so, empty
    | Ldot (lid, s) ->
      let leftmost, rest = aux lid.txt in
      leftmost, rest ^^ S.dot ^^ break 0 ^^ str_or_op s.txt
    | Lapply (l1, l2) ->
      let leftmost, rest = aux l1.txt in
      (leftmost, rest ^^ break 0 ^^ parens (longident l2.txt))
  in
  let leftmost_chunk, rest = aux l in
  group (leftmost_chunk ^^ nest 2 rest)
;;

let constr_ident = function
  | Longident.Str "[]" -> S.lbracket ^^ S.rbracket
  | Str "()" -> S.lparen ^^ S.rparen
  | so -> str_or_op so
;;

let constr_longident (cstr : Longident.t) =
  match cstr.desc with
  | Lident (Str "[]") -> S.lbracket ^^ S.rbracket
  | Lident (Str "()") -> S.lparen ^^ S.rparen
  | _ -> longident cstr
;;

let direction = function
  | Asttypes.Upto -> S.to_
  | Downto -> S.downto_
;;

let private_ = function
  | Asttypes.Private -> S.private_
  | Public -> empty
;;

let nonrec_ = function
  | Asttypes.Recursive -> empty
  | Nonrecursive -> S.nonrec_
;;

let mutable_ = function
  | Asttypes.Mutable -> S.mutable_
  | Immutable -> empty
;;

let virtual_ = function
  | Asttypes.Virtual -> S.virtual_
  | Concrete -> empty
;;

let override_ = function
  | Asttypes.Fresh -> empty
  | Override -> S.bang
;;

let array_delimiters = function
  | Asttypes.Immutable -> S.lbracket_colon, S.colon_rbracket
  | Mutable -> S.lbracket_pipe, S.pipe_rbracket
;;

(* N.B. [stringf] is important here: suffixed number come out of the lexer as a
   single token. We can't use ^^ here. *)
let constant c =
  match c.pconst_desc with
  | Pconst_float (sign, nb, None) | Pconst_integer (sign, nb, None) ->
    optional string sign ^^ string nb
  | Pconst_float (sign, nb, Some suffix)
  | Pconst_integer (sign, nb, Some suffix) ->
    optional string sign ^^ stringf "%s%c" nb suffix
  | Pconst_unboxed_integer (sign, nb, suffix) ->
    optional string sign ^^ stringf "#%s%c" nb suffix
  | Pconst_unboxed_float (sign, nb, None) ->
    optional string sign ^^ stringf "#%s" nb
  | Pconst_unboxed_float (sign, nb, Some suffix) ->
    optional string sign ^^ stringf "#%s%c" nb suffix
  | Pconst_char (_, src) -> stringf "%s" src
  | Pconst_untagged_char (_, src) -> stringf "#%s" src
  | Pconst_string (s, _, None) -> String_lit.pp s
  | Pconst_string (s, _, Some delim) -> fancy_string "{%s|%s|%s}" delim s delim
;;

let separate_loc_list sep f = separate_map sep (fun l -> f l.txt)
let modality (Modality s) = string s
let modalities = separate_loc_list (break 1) modality

let with_modalities ~modalities:l t =
  match l with
  | No_modalities -> t
  | Modalities { modalities = l; _ } -> t ^?^ group (S.atat ^/^ modalities l)
;;

let mode (Mode s) = string s

let modes = function
  | No_modes -> empty
  | Modes { modes; _ } -> separate_loc_list (break 1) mode modes
;;

let mode_legacy = function
  | Mode ("local" | "once" | "unique" as s) -> stringf "%s_" s
  | _ -> assert false
;;

let modes_legacy = function
  | No_modes -> empty
  | Modes { modes; _ } -> separate_loc_list (break 1) mode_legacy modes
;;

let with_modes ?(extra_nest = Fun.id) ~modes:l t =
  match l with
  | No_modes -> t
  | _ ->
    let modes = extra_nest @@ group (S.at ^/^ modes l) in
    match t with
    | Empty -> modes
    | _ -> t ^^ group (break 1 ^^ modes)
;;

let with_atat_modes ?(extra_nest = Fun.id) ~modes:l t =
  match l with
  | No_modes -> t
  | _ -> t ^?^ extra_nest @@ group (S.atat ^/^ modes l)
;;

module rec Attribute : sig
  val pp_floating : attribute -> t
  val pp_list : ?item:bool -> attributes -> t
  val pp_attr_name : string list loc -> t
  val attach : ?extra_nest:(t -> t) -> ?item:bool -> attrs:attributes -> t -> t
end = struct
  let pp_attr_name ids = separate_map S.dot string ids.txt

  let pp lbat name payload =
    group
      (lbat
       ^^ pp_attr_name name
       ^^ nest 2 (Payload.pp payload)
       ^^ hugging ~indent:2 S.rbracket)
  ;;

  let pp_floating { attr_name; attr_payload; attr_loc = _; attr_tokens = _ } =
    pp S.lbracket_atatat attr_name attr_payload
  ;;

  let pp
    ?(item = false)
    { attr_name; attr_payload; attr_loc = _; attr_tokens = _ }
    =
    pp (if item then S.lbracket_atat else S.lbracket_at) attr_name attr_payload
  ;;

  let pp_list ?item = function
    | No_attributes -> empty
    | Attributes { attributes = l; _ } ->
      group @@ separate_map (break 1) (pp ?item) l
  ;;

  let attach ?(extra_nest = Fun.id) ?item ~attrs t =
    match attrs with
    | No_attributes -> t
    | _ -> group (t ^?^ extra_nest (pp_list ?item attrs))
  ;;
end

and Ext_attribute : sig
  val decorate : t -> ext_attribute -> t
  val decorate_value_binding : t -> ext_attribute -> t

  val decorate_optional_override
    :  t
    -> Asttypes.override_flag
    -> ext_attribute
    -> t
end = struct
  let decorate ?(space = true) ~between kw { pea_ext; pea_attrs } =
    let kw_with_ext =
      match pea_ext with
      | None -> kw
      | Some lst_loc ->
        kw
        ^^ between
        ^^ string "%"
        ^^ separate_map (group (S.dot ^^ break 0)) string lst_loc.txt
    in
    let ( ++ ) = if space then ( ^?^ ) else ( ^^ ) in
    let indent =
      (* align attrs *)
      if space then 2 else Requirement.to_int (requirement kw_with_ext)
    in
    kw_with_ext ++ nest indent (Attribute.pp_list pea_attrs)
  ;;

  let decorate_optional_override kw ovr =
    let kw, between =
      match ovr with
      | Asttypes.Fresh -> kw, empty
      | Override -> kw ^^ S.bang, break 1
    in
    decorate kw ~between
  ;;

  let decorate_value_binding = decorate ~between:empty ~space:false
  let decorate kw ea = decorate ~between:empty kw ea
end

and Extension : sig
  val pp : ?preceeding:Preceeding.t -> ?floating:bool -> extension -> t
  val pp_toplevel : toplevel_extension -> t
end = struct
  let payload_indent = function
    | PTyp _
    | PPat _
    | PString _
    | PStr { pst_items = [ _ ]; _ }
    | PSig { psg_items = [ _ ]; _ } -> 2
    | PStr _ | PSig _ -> 0
  ;;

  let pp_classic ?preceeding ~floating names payload =
    let name = Attribute.pp_attr_name names in
    let opn, indent =
      if floating
      then S.lbracket_percentpercent, payload_indent payload
      else S.lbracket_percent, 2
    in
    let opn, pre_nest = Preceeding.group_with preceeding opn in
    opn
    ^^ pre_nest (name ^^ nest indent (Payload.pp payload ^^ hugging S.rbracket))
  ;;

  let pp ?preceeding ?(floating = false) (ext_name, ext_payload, _tokens) =
    match ext_payload with
    | PString (s, delim) ->
      let ext_name = String.concat "." ext_name.txt in
      (* Careful: single token! *)
      let percent = if floating then "%%" else "%" in
      let blank = if delim <> "" then " " else "" in
      let s =
        fancy_string "{%s%s%s%s|%s|%s}" percent ext_name blank delim s delim
      in
      Preceeding.group_with preceeding s |> fst
    | _ -> group (pp_classic ?preceeding ~floating ext_name ext_payload)
  ;;

  let pp_toplevel { te_ext; te_attrs; te_pre_doc; te_post_doc } =
    pp ~floating:true te_ext
    |> Attribute.attach ~item:true ~attrs:te_attrs
    |> Doc.attach ?pre_doc:te_pre_doc ?post_doc:te_post_doc
  ;;
end

and Payload : sig
  val pp : payload -> t
end = struct
  let pp = function
    | PString _ -> assert false (* handled in Extension *)
    | PStr s ->
      let doc = Structure.pp_implementation s in
      (match doc with
       | Empty -> doc
       | _ ->
         break 1
         ^^ doc
         ^^ if Object_type_at.End.of_structure s then break 1 else empty)
    | PSig s ->
      S.colon
      ^/^ Signature.pp_interface s
      ^^ if Object_type_at.End.of_signature s then break 1 else empty
    | PTyp c ->
      S.colon
      ^/^ Core_type.pp c
      ^^ if Object_type_at.End.of_core_type c then break 1 else empty
    | PPat (p, eo) ->
      S.qmark
      ^/^ Pattern.pp p
      ^^
      match eo with
      | None -> empty
      | Some e -> break 1 ^^ S.when_ ^/^ Expression.pp e
  ;;
end

(** {1 Core language} *)
(** {2 Type expressions} *)


and Type_constructor : sig
  val pp_core_type
    :  ?class_:bool
    -> ?preceeding:Preceeding.t
    -> Tokens.seq
    -> core_type list
    -> Longident.t
    -> t

  val pp_class_constr : core_type list -> Longident.t -> t
  val pp_decl : Tokens.seq -> ptype_params -> t -> t
  val pp_class_info_decl : ptype_params -> string -> t
end = struct
  type params_delimiters =
    | Brackets of { spaces_required : bool }
    | Parens of { omit_when_single_param : bool }

  let pp
    (type a)
    ?preceeding
    ~(pp_arg : ?preceeding:Preceeding.t -> a -> t)
    delims
    (args : a list)
    ty_doc
    =
    let flatness = flatness_tracker () in
    let left, right, omit =
      match delims with
      | Brackets { spaces_required } ->
        let sp = if spaces_required then break 1 else empty in
        let closing =
          if spaces_required
          then break 1 ^^ S.rbracket
          else hugging ~indent:1 S.rbracket
        in
        S.lbracket ^^ sp, closing, false
      | Parens { omit_when_single_param } ->
        let extra_space = vanishing_whitespace (Condition.flat flatness) nbsp in
        S.lparen ^^ extra_space, extra_space ^^ S.rparen, omit_when_single_param
    in
    match args with
    | [] -> Preceeding.group_with preceeding ty_doc |> fst
    | arg :: args ->
      match args with
      | [] when omit ->
        let pre_nest = Preceeding.implied_nest preceeding in
        pp_arg ?preceeding arg ^/^ pre_nest @@ nest 2 ty_doc
      | _ ->
        let left, pre_nest = Preceeding.(preceeding + tight left ~indent:2) in
        let comma_pre = Preceeding.spaced S.comma in
        let left_and_args =
          List.fold_left
            (fun acc arg ->
              acc ^^ break 0 ^^ pre_nest (pp_arg ~preceeding:comma_pre arg))
            (pp_arg ~preceeding:left arg)
            args
        in
        group ~flatness (left_and_args ^^ pre_nest right)
        ^/^ pre_nest
        @@ nest 2 ty_doc
  ;;

  let pp_core_type ?(class_ = false) ?preceeding tokens args lid =
    let delims =
      Parens
        { omit_when_single_param = args <> [] && not (starts_with LPAREN tokens)
        }
    in
    let lid = (if class_ then S.hash else empty) ^^ longident lid in
    pp ?preceeding ~pp_arg:Core_type.pp delims args lid
  ;;

  let pp_decl tokens params name =
    let delims =
      Parens
        { omit_when_single_param =
            params <> []
            && not (List.exists (Tokens.is_token ~which:LPAREN) tokens)
        }
    in
    pp ~pp_arg:Type_param.pp delims params name
  ;;

  (* '[' followed by '<' will be parsed as LBRACKETGREATER without a space between the two symbols. A similar thing happens for '>' followed by ']'
     *)
  let would_lex_differently = function
    | [] -> false
    | first :: rest ->
      let rec last_is_obj_or_quote = function
        | [] -> false
        | [ x ] -> Object_type_at.End.of_core_type x
        | _ :: xs -> last_is_obj_or_quote xs
      in
      Object_type_at.Start.of_core_type first || last_is_obj_or_quote rest
  ;;

  let pp_class_constr args lid =
    let delims = Brackets { spaces_required = would_lex_differently args } in
    let lid = longident lid in
    pp ~pp_arg:Core_type.pp delims args lid
  ;;

  let pp_class_info_decl params name =
    let delims = Brackets { spaces_required = false } in
    pp ~pp_arg:Type_param.pp delims params (string name)
  ;;
end

and Core_type : sig
  val pp : ?preceeding:Preceeding.t -> core_type -> t
  val pp_for_decl : core_type -> t

  module Arrow : sig
    type printer = ?preceeding:Preceeding.t -> unit -> t

    val pp_ret_ty : modes * modes * core_type -> printer

    val components
      :  core_type
      -> (bound_ty_var list * arrow_arg list * (modes * modes * core_type))
           option

    val pp
      :  ?preceeding:Preceeding.t
      -> flatness
      -> bound_ty_var list
      -> arrow_arg list
      -> pp_rhs:printer
      -> t

    val pp_for_descr
      :  flatness
      -> bound_ty_var list
      -> arrow_arg list
      -> pp_rhs:printer
      -> t
  end

  val pp_poly_bindings : ?preceeding:Preceeding.t -> bound_ty_var list -> t

  val pp_var
    :  ?preceeding:Preceeding.t
    -> ?attrs:attributes
    -> string
    -> jkind_annotation option
    -> t

  val pp_any
    :  ?preceeding:Preceeding.t
    -> ?attrs:attributes
    -> jkind_annotation option
    -> t
end = struct
  let squote var_name =
    let opt_space =
      if String.length var_name >= 2 && String.get var_name 1 = '\''
      then break 1
      else empty
    in
    group (S.squote ^^ opt_space ^^ string var_name)
  ;;

  let pp_var ?preceeding ?(attrs = No_attributes) var_name jkind =
    let quote_var = squote var_name in
    let var, pre_nest = Preceeding.group_with preceeding quote_var in
    let var = Attribute.attach ~extra_nest:pre_nest ~attrs var in
    match jkind with
    | None -> var
    | Some k -> var ^/^ pre_nest (S.colon ^/^ Jkind_annotation.pp k)
  ;;

  let pp_any ?preceeding ?(attrs = No_attributes) jkind =
    let any, pre_nest = Preceeding.group_with preceeding S.underscore in
    let any = Attribute.attach ~extra_nest:pre_nest ~attrs any in
    match jkind with
    | None -> any
    | Some k -> any ^/^ pre_nest (S.colon ^/^ Jkind_annotation.pp k)
  ;;

  let pp_poly_bindings ?preceeding bound_vars =
    let pp_bound { pbtv_name = var; pbtv_kind = jkind; _ } =
      let var_and_kind = pp_var var.Location.txt jkind in
      match jkind with
      | None -> var_and_kind
      | Some _ -> parens var_and_kind
    in
    match bound_vars with
    | [] -> assert false
    | v :: vs ->
      let v, pre_nest = Preceeding.group_with preceeding (pp_bound v) in
      let vs = List.map (fun v -> pre_nest (pp_bound v)) vs in
      flow (break 1) (v :: vs)
  ;;

  let pp_repr_bindings ?preceeding bound_vars =
    let pp_bound var_name =
      let quote_var = squote var_name.Location.txt in
      parens (S.repr__ ^/^ quote_var)
    in
    match bound_vars with
    | [] -> assert false
    | v :: vs ->
      let v, pre_nest = Preceeding.group_with preceeding (pp_bound v) in
      let vs = List.map (fun v -> pre_nest (pp_bound v)) vs in
      flow (break 1) (v :: vs)
  ;;

  let pp_newlayout_bindings ?preceeding = function
    | [] -> assert false
    | v :: vs ->
      let string s = string s.Location.txt in
      let v, pre_nest = Preceeding.group_with preceeding (string v) in
      let vs = List.map (fun v -> pre_nest (string v)) vs in
      flow (break 1) (v :: vs)
  ;;

  module Arrow = struct
    type printer = ?preceeding:Preceeding.t -> unit -> t

    let rec collect_args rev_args = function
      | No_modes, No_modes, { ptyp_desc = Ptyp_arrow arrow; _ } ->
        (* there can't be attributes on Ptyp_arrow, they'd be on Ptyp_parens *)
        collect_args
          (arrow.domain :: rev_args)
          (arrow.codom_legacy_modes, arrow.codom_modes, arrow.codom_type)
      | codom -> List.rev rev_args, codom
    ;;

    let components ct =
      match ct.ptyp_desc with
      | Ptyp_arrow { domain = dom; codom_legacy_modes; codom_type; codom_modes }
        ->
        let args, ret_ty =
          collect_args [ dom ] (codom_legacy_modes, codom_modes, codom_type)
        in
        Some ([], args, ret_ty)
      | Ptyp_poly
          ( poly_params
          , { ptyp_desc =
                Ptyp_arrow
                  { domain = dom; codom_legacy_modes; codom_type; codom_modes }
            ; ptyp_attributes = No_attributes
            ; _
            } ) ->
        let args, ret_ty =
          collect_args [ dom ] (codom_legacy_modes, codom_modes, codom_type)
        in
        Some (poly_params, args, ret_ty)
      | _ -> None
    ;;

    let pp_arg_moded_ty pre_m post_m ty ?preceeding () =
      let pre_nest = Preceeding.implied_nest preceeding in
      let pre_ty =
        match pre_m with
        | No_modes -> Core_type.pp ?preceeding ty
        | _ ->
          let pre, _ = Preceeding.(preceeding + spaced (modes_legacy pre_m)) in
          Core_type.pp ~preceeding:pre ty
      in
      with_modes ~modes:post_m pre_ty ~extra_nest:pre_nest
    ;;

    let pp_ret_ty (pre_m, post_m, ty) = pp_arg_moded_ty pre_m post_m ty

    let pp_arg
      ?preceeding
      { aa_lbl
      ; aa_legacy_modes
      ; aa_type
      ; aa_modes
      ; aa_doc
      ; aa_tokens
      ; aa_loc = _
      }
      =
      let pre_nest = Preceeding.implied_nest preceeding in
      let arg =
        match aa_lbl with
        | Nolabel ->
          pp_arg_moded_ty ?preceeding aa_legacy_modes aa_modes aa_type ()
        | Labelled s ->
          let lbl, _ = Preceeding.group_with preceeding (string s ^^ S.colon) in
          lbl
          ^^ break 0
          ^^ nest 2
          @@ pre_nest (pp_arg_moded_ty aa_legacy_modes aa_modes aa_type ())
        | Optional s ->
          let lbl =
            if List.exists
                 (function
                   | Tokens.{ desc = Token (OPTLABEL _, _); _ } -> true
                   | _ -> false)
                 aa_tokens
            then stringf "?%s:" s
            else S.qmark ^^ string s ^^ S.colon
          in
          let lbl, _ = Preceeding.group_with preceeding lbl in
          lbl
          ^^ break 0
          ^^ nest 2
          @@ pre_nest (pp_arg_moded_ty aa_legacy_modes aa_modes aa_type ())
      in
      let arg = group arg ^?^ nest 2 @@ pre_nest @@ optional Doc.pp aa_doc in
      group arg
    ;;

    let pp
      ?(for_descr = false)
      flatness
      ?preceeding
      poly_params
      args
      ~(pp_rhs : printer)
      =
      let extra_space_vanishing_cond = Condition.flat flatness in
      let mk_pre_doc token =
        (* TODO: swap vanishing nbsp with break, so we can use
           [Preceeding.spaced] *)
        group (token ^/^ vanishing_whitespace extra_space_vanishing_cond nbsp)
      in
      let first_pre, pre_nest =
        if for_descr
        then
          let pre, pre_nest =
            Preceeding.(preceeding + tight ~indent:3 (mk_pre_doc S.colon))
          in
          Some pre, pre_nest
        else preceeding, Preceeding.implied_nest preceeding
      in
      let params, preceeding, first_pre_nest =
        match poly_params with
        | [] -> empty, first_pre, Fun.id
        | _ ->
          let polys = pp_poly_bindings ?preceeding:first_pre poly_params in
          let dot_pre = Preceeding.tight ~indent:3 (mk_pre_doc S.dot) in
          polys ^^ break 0, Some dot_pre, pre_nest
      in
      let arrow_pre = Preceeding.tight (S.rarrow ^^ break 1) ~indent:3 in
      let args =
        List.mapi
          (fun i arg ->
            if i = 0
            then first_pre_nest @@ pp_arg ?preceeding arg
            else pre_nest @@ pp_arg ~preceeding:arrow_pre arg)
          args
        |> separate (break 1)
      in
      params ^^ args ^/^ pre_nest @@ pp_rhs ~preceeding:arrow_pre ()
    ;;

    let pp_for_descr descr_flatness poly_params args ~pp_rhs =
      pp ~for_descr:true descr_flatness poly_params args ~pp_rhs
    ;;

    let pp ?preceeding ct_flatness poly_params args ~pp_rhs =
      pp ?preceeding ct_flatness poly_params args ~pp_rhs
    ;;
  end

  let rec pp
    ?preceeding
    ({ ptyp_desc = _; ptyp_attributes; ptyp_tokens = _; ptyp_loc = _ } as ct)
    =
    match ct.ptyp_desc with
    | Ptyp_any jk -> pp_any ?preceeding ~attrs:ptyp_attributes jk
    | Ptyp_var (s, jk) -> pp_var ?preceeding s ~attrs:ptyp_attributes jk
    | _ ->
      let desc_doc =
        match Arrow.components ct with
        | None -> group (pp_desc ?preceeding ct)
        | Some (poly_params, args, ret) ->
          let flatness = flatness_tracker () in
          Arrow.pp
            ?preceeding
            flatness
            poly_params
            args
            ~pp_rhs:(Arrow.pp_ret_ty ret)
          |> group ~flatness
      in
      let extra_nest = Preceeding.implied_nest preceeding in
      Attribute.attach desc_doc ~extra_nest ~attrs:ptyp_attributes

  and pp_desc ?preceeding ct =
    let tokens = ct.ptyp_tokens in
    match ct.ptyp_desc with
    | Ptyp_any _ | Ptyp_var _ | Ptyp_arrow _ -> assert false
      (* handled in [pp] *)
    | Ptyp_tuple elts -> pp_tuple ?preceeding elts
    | Ptyp_unboxed_tuple elts ->
      let hlparen, pre_nest = Preceeding.group_with preceeding S.hash_lparen in
      hlparen ^^ pre_nest (pp_tuple elts ^^ hugging S.rparen)
    | Ptyp_constr (args, lid) ->
      Type_constructor.pp_core_type ?preceeding tokens args lid.txt
    | Ptyp_object (fields, closed) -> pp_object ?preceeding fields closed
    | Ptyp_class (args, lid) ->
      Type_constructor.pp_core_type ?preceeding ~class_:true tokens args lid.txt
    | Ptyp_alias (ct, name, jkind) -> pp_alias ?preceeding ct name jkind
    | Ptyp_variant (fields, cf, lbls) ->
      pp_variant ?preceeding ~tokens fields cf lbls
    | Ptyp_poly (bound_vars, ty) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      let pre_vars = pp_poly_bindings ?preceeding bound_vars in
      group (pre_vars ^^ break 0 ^^ pre_nest S.dot) ^/^ pre_nest (pp ty)
    | Ptyp_repr (bound_vars, ty) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      let pre_vars = pp_repr_bindings ?preceeding bound_vars in
      group (pre_vars ^^ break 0 ^^ pre_nest S.dot) ^/^ pre_nest (pp ty)
    | Ptyp_newlayout (bound_vars, ty) ->
      let preceeding, pre_nest =
        Preceeding.(preceeding + spaced S.layout__ ~indent:2)
      in
      let pre_vars = pp_newlayout_bindings ~preceeding bound_vars in
      group (pre_vars ^^ break 0 ^^ pre_nest S.dot) ^/^ pre_nest (pp ty)
    | Ptyp_package (ext_attrs, pkg) -> package_type ?preceeding ext_attrs pkg
    | Ptyp_open (lid, ct) ->
      let space =
        match ct.ptyp_desc with
        | Ptyp_unboxed_tuple _ -> break 1
        | _ -> empty
      in
      let pre_lid, pre_nest =
        Preceeding.group_with preceeding (longident lid.txt ^^ S.dot)
      in
      pre_lid ^^ pre_nest (space ^^ pp ct)
    | Ptyp_quote ct ->
      let preceeding, pre_nest =
        Preceeding.(preceeding + spaced S.lt_lbracket)
      in
      pp ~preceeding ct ^/^ pre_nest S.rbracket_gt
    | Ptyp_splice ct ->
      let spaces =
        match ct.ptyp_desc with
        | Ptyp_quote _ -> 1
        | _ -> 0
      in
      let preceeding, _ =
        Preceeding.(preceeding + tight (S.dollar ^^ break spaces))
      in
      pp ~preceeding ct
    | Ptyp_of_kind jkind ->
      let pre_type, pre_nest = Preceeding.group_with preceeding S.type_ in
      pre_type ^/^ pre_nest (S.colon ^/^ Jkind_annotation.pp jkind)
    | Ptyp_extension ext ->
      Extension.pp ext |> Preceeding.group_with preceeding |> fst
    | Ptyp_parens ct -> pp_parens ?preceeding ct

  and pp_parens ?preceeding ct =
    let lparen, pre_nest = Preceeding.(preceeding + tight S.lparen) in
    pp ~preceeding:lparen ct ^^ pre_nest (hugging ~indent:1 S.rparen)

  and pp_variant
    ?(compact = true)
    ?preceeding
    ~tokens
    fields
    (cf : Asttypes.closed_flag)
    lbls
    =
    let pre_nest = Preceeding.implied_nest preceeding in
    let pp_fields bracket =
      let init =
        bracket ^?^ if pipe_before_child tokens then S.pipe else empty
      in
      match fields with
      | [] -> fst (Preceeding.group_with preceeding init)
      | rf :: rfs ->
        let indent = Requirement.to_int (requirement init) + 1 in
        let first_pre, _ = Preceeding.(preceeding + spaced init) in
        (* TODO: should [Preceeding.spaced] always put a [nbsp] instead of a
           [break 1]? *)
        let pipe_pre = Preceeding.mk S.pipe nbsp ~indent in
        let rf = row_field first_pre rf in
        let rfs = List.map (fun rf -> pre_nest (row_field pipe_pre rf)) rfs in
        separate (if compact then break 1 else hardline) (rf :: rfs)
    in
    match cf, lbls with
    | Closed, None -> pp_fields S.lbracket ^/^ pre_nest S.rbracket
    | Open, None -> pp_fields S.lbracket_gt ^/^ pre_nest S.rbracket
    | Closed, Some [] -> pp_fields S.lbracket_lt ^/^ pre_nest S.rbracket
    | Closed, Some labels ->
      pp_fields S.lbracket_lt
      ^/^ pre_nest
            (S.gt ^/^ separate_map (break 1) pp_poly_tag labels ^/^ S.rbracket)
    | Open, Some _ -> assert false

  and row_field
    preceeding
    { prf_desc; prf_attributes; prf_doc; prf_loc = _; prf_tokens = _ }
    =
    let pre_nest = Preceeding.implied_nest (Some preceeding) in
    let extra_nest x = nest 2 (pre_nest x) in
    row_field_desc preceeding prf_desc
    |> Attribute.attach ~extra_nest ~attrs:prf_attributes
    |> Doc.attach ~possibly_ambiguous:false ~extra_nest ?post_doc:prf_doc

  and row_field_desc preceeding = function
    | Rinherit ct -> pp ~preceeding ct
    | Rtag (label, _, []) ->
      pp_poly_tag label.txt |> Preceeding.group_with (Some preceeding) |> fst
    | Rtag (label, has_const, at_types) ->
      let pre_tag, pre_nest =
        Preceeding.group_with
          (Some preceeding)
          (pp_poly_tag label.txt ^/^ S.of_)
      in
      let args =
        (if has_const then S.ampersand ^^ break 1 else empty)
        ^^ separate_map (break 1 ^^ S.ampersand ^^ break 1) pp at_types
      in
      (* N.B. the [nest 0] below mimics ocamlformat, but feels *wrong*. *)
      group (pre_tag ^/^ pre_nest (nest 0 args))

  and pp_poly_tag lbl = S.bquote ^^ string lbl

  and pp_tuple ?preceeding elts =
    let pp_elt ?preceeding (lbl_opt, ct) =
      match lbl_opt with
      | None -> pp ?preceeding ct
      | Some s ->
        let lbl, pre_nest =
          string s ^^ S.colon ^^ break 0 |> Preceeding.group_with preceeding
        in
        lbl ^^ pre_nest (pp ct)
    in
    let pre_nest = Preceeding.implied_nest preceeding in
    (* Like ocamlformat, a [*] starts a line and is followed by its element. *)
    let star = Preceeding.mk S.star nbsp in
    let elts =
      List.mapi
        (fun i elt ->
          if i = 0
          then pp_elt ?preceeding elt
          else pre_nest (pp_elt ~preceeding:star elt))
        elts
    in
    separate (break 1) elts

  and package_type ?preceeding ext_attrs mty =
    let module_ = Ext_attribute.decorate S.module_ ext_attrs in
    (* [(module S] stays on one line. *)
    let preceeding, pre_nest =
      Preceeding.(preceeding + spaced ~indent:2 (S.lparen ^^ module_))
    in
    Module_type.pp ~preceeding mty ^^ pre_nest (hugging ~indent:2 S.rparen)

  and pp_object ?preceeding fields closed =
    let lt, pre_nest = Preceeding.group_with preceeding S.lt in
    let fields_doc = separate_map (break 1) object_field fields in
    let fields_and_dotdot =
      match fields, closed with
      | _, Asttypes.Closed -> fields_doc
      | _, Open -> fields_doc ^?^ S.dotdot
    in
    lt ^/^ pre_nest (nest 2 fields_and_dotdot ^/^ S.gt)

  and object_field
    { pof_desc; pof_attributes; pof_doc; pof_tokens; pof_loc = _ }
    =
    let semi = List.exists is_semi pof_tokens in
    prefix
      (group (object_field_desc pof_desc))
      (Attribute.pp_list pof_attributes ^?^ optional Doc.pp pof_doc)
    ^^ if semi then hugging S.semi else empty

  and object_field_desc = function
    | Oinherit ct -> pp ct
    | Otag (lbl, ct) -> string lbl.txt ^^ S.colon ^/^ pp ct

  and pp_alias ?preceeding aliased alias jkind =
    let pre_nest = Preceeding.implied_nest preceeding in
    let aliased = pp ?preceeding aliased in
    let parens d = if Option.is_none jkind then d else parens d in
    let alias =
      match alias with
      | None -> pp_any jkind
      | Some var -> pp_var var.txt jkind
    in
    group (aliased ^/^ pre_nest (S.as_ ^/^ nest 2 (parens alias)))
  ;;

  let pp_for_decl
    ({ ptyp_desc; ptyp_attributes; ptyp_tokens; ptyp_loc = _ } as ct)
    =
    match ptyp_desc with
    | Ptyp_variant (rf, cf, lbls) ->
      pp_variant ~compact:false ~tokens:ptyp_tokens rf cf lbls
      |> Attribute.attach ~attrs:ptyp_attributes
    | _ -> pp ct
  ;;

  let pp ?preceeding ct = pp ?preceeding ct
end

(** {2 Patterns} *)


and Pattern : sig
  val pp : ?preceeding:Preceeding.t -> pattern -> t
end = struct
  let rec pp ?preceeding p =
    let pat_lvl = flatness_tracker () in
    group ~flatness:pat_lvl (pp_desc ~preceeding pat_lvl p)
    |> Attribute.attach ~attrs:p.ppat_attributes

  and pp_desc ~preceeding pat_flatness p =
    let ( !! ) kw = Ext_attribute.decorate kw p.ppat_ext_attr in
    match p.ppat_desc with
    | Ppat_any -> Preceeding.group_with preceeding S.underscore |> fst
    | Ppat_var name ->
      Preceeding.group_with preceeding (str_or_op name.txt) |> fst
    | Ppat_alias (p, alias) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      pp ?preceeding p
      ^^ (* try to fit the alias at the end of the current line, but prioritize
            keeping the [as alias] together over filling the line. *)
         group
           (break 1
            ^^ pre_nest
            @@ nest 2 (group (S.as_ ^/^ str_or_op alias.txt)))
    | Ppat_constant c -> Preceeding.group_with preceeding (constant c) |> fst
    | Ppat_unboxed_unit ->
      Preceeding.group_with preceeding (S.hash_lparen ^^ S.rparen) |> fst
    | Ppat_unboxed_bool b ->
      Preceeding.group_with preceeding (if b then S.hashtrue else S.hashfalse)
      |> fst
    | Ppat_interval (c1, c2) ->
      group (constant c1 ^/^ S.dotdot ^/^ constant c2)
      |> Preceeding.group_with preceeding
      |> fst
    | Ppat_tuple (elts, closed) -> pp_tuple ?preceeding closed elts
    | Ppat_unboxed_tuple (elts, closed) ->
      Parens_tuple.pp
        ~preceeding
        ~closed:(closed = Closed)
        ~pp_elt:pp
        Unboxed
        pat_flatness
        ~attrs:No_attributes
        elts
    | Ppat_construct (lid, arg) -> pp_construct ~preceeding lid arg
    | Ppat_variant (lbl, arg) -> pp_variant ~preceeding lbl arg
    | Ppat_record (fields, cf) ->
      pp_record ~preceeding (nb_semis p.ppat_tokens) cf fields
    | Ppat_record_unboxed_product (fields, cf) ->
      pp_record ~preceeding ~unboxed:true (nb_semis p.ppat_tokens) cf fields
    | Ppat_array (mut, ps) ->
      pp_array ~preceeding (nb_semis p.ppat_tokens) mut ps
    | Ppat_or (p1, p2) ->
      (* All the alternatives fit on one line, or each goes on its own. *)
      let rec alternatives ~cmt_before p =
        match p with
        | { ppat_desc = Ppat_or (p1, p2)
          ; ppat_attributes = No_attributes
          ; ppat_tokens
          ; _
          } ->
          alternatives ~cmt_before p1
          @ alternatives
              ~cmt_before:(comment_attached_to_first_child ppat_tokens)
              p2
        | _ -> [ cmt_before, p ]
      in
      let pre_nest = Preceeding.implied_nest preceeding in
      (* There's no point in breaking after a [|]. *)
      let pipe_pre = Preceeding.mk S.pipe nbsp in
      alternatives ~cmt_before:false p1
      @ alternatives
          ~cmt_before:(comment_attached_to_first_child p.ppat_tokens)
          p2
      |> List.mapi (fun i (cmt_before, p) ->
        ( cmt_before
        , if i = 0
          then pp ?preceeding p
          else pre_nest (pp ~preceeding:pipe_pre p) ))
      |> or_alternatives
    | Ppat_constraint (p, ty, modes) -> pp_constraint ~preceeding p ty modes
    | Ppat_type lid ->
      Preceeding.group_with preceeding (S.hash ^^ longident lid.txt) |> fst
    | Ppat_lazy p ->
      let lazy_, pre_nest = Preceeding.group_with preceeding !!S.lazy_ in
      lazy_ ^^ pp_arg ~pre_nest (pp p)
    | Ppat_unpack (path, ty) -> pp_unpack ~preceeding p.ppat_ext_attr path ty
    | Ppat_exception p ->
      let exn, pre_nest = Preceeding.group_with preceeding !!S.exception_ in
      exn ^^ pp_arg ~pre_nest (pp p)
    | Ppat_effect (p1, p2) ->
      let eff, pre_nest = Preceeding.group_with preceeding !!S.effect_ in
      eff ^/^ pre_nest @@ nest 2 (pp p1 ^^ S.comma ^/^ pp p2)
    | Ppat_extension ext -> Extension.pp ?preceeding ext
    | Ppat_open (lid, p) -> pp_open ~preceeding lid p
    | Ppat_parens { pat; optional } ->
      pp_parens ~preceeding ~optional pat_flatness pat
    | Ppat_list elts -> pp_list ~preceeding (nb_semis p.ppat_tokens) elts
    | Ppat_cons (hd, tl) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      group (pp_cons ?preceeding hd ^/^ pre_nest (pp_cons ~on_right:true tl))

  and pp_cons ?preceeding ?(on_right = false) lst =
    match lst.ppat_desc with
    | Ppat_cons (hd, tl) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      pp_cons ?preceeding ~on_right hd
      ^/^ pre_nest
            (pp_cons ~on_right:true tl
             |> Attribute.attach ~attrs:lst.ppat_attributes)
    | _ ->
      let preceeding =
        if on_right
        then (
          assert (Option.is_none preceeding);
          Some (Preceeding.spaced S.cons))
        else preceeding
      in
      pp ?preceeding lst

  and pp_parens ~preceeding ~optional flatness pat =
    match pat.ppat_desc with
    | Ppat_tuple (pats, closed) ->
      Parens_tuple.pp
        ~preceeding
        ~closed:(closed = Closed)
        ~pp_elt:pp
        (if optional then Optional else Regular)
        flatness
        ~attrs:pat.ppat_attributes
        pats
    | Ppat_or _ when not optional ->
      (* Like ocamlformat:
         {v
           ( A
           | B )
         v} *)
      let space () = vanishing_whitespace (Condition.flat flatness) nbsp in
      let before, pre_nest =
        Preceeding.(preceeding + tight (S.lparen ^^ space ()) ~indent:0)
      in
      pp ~preceeding:before pat ^^ pre_nest (space () ^^ S.rparen)
    | _ ->
      let before, after =
        (* No break? *)
        if optional
        then
          let cond = Condition.flat flatness in
          opt_token cond "(", hugging ~indent:1 (opt_token cond ")")
        else S.lparen, hugging ~indent:1 S.rparen
      in
      let before, pre_nest =
        (* we explicitely pass the indent as it is guessed incorrectly for
           vanishing tokens... *)
        Preceeding.(preceeding + tight before ~indent:1)
      in
      pp ~preceeding:before pat ^^ pre_nest after

  and pp_open ~preceeding lid p =
    let space =
      match p.ppat_desc with
      | Ppat_unboxed_tuple _ | Ppat_record_unboxed_product _ -> 1
      | _ -> 0
    in
    let lid = longident lid.txt in
    let pre_lid, pre_nest = Preceeding.group_with preceeding lid in
    pre_lid ^^ pre_nest (S.dot ^^ nest 2 (break space ^^ pp p))

  and pp_delimited_seq ~preceeding (opn, cls) nb_semis = function
    | [] ->
      let opn, pre_nest = Preceeding.group_with preceeding opn in
      group (opn ^^ pre_nest cls)
    | elts ->
      let semi_as_term = List.compare_length_with elts nb_semis = 0 in
      let pre_opn, pre_nest =
        (* Is [~indent:2] correct for arrays? *)
        Preceeding.(preceeding + spaced opn ~indent:2)
      in
      let semi_as_pre = Preceeding.semi in
      let opn_and_pats =
        List.mapi
          (fun i pat ->
            if i = 0
            then pp ~preceeding:pre_opn pat
            else pre_nest (pp ~preceeding:semi_as_pre pat))
          elts
      in
      separate (break 0) opn_and_pats
      ^^ (if semi_as_term then break 0 ^^ S.semi else empty)
      ^/^ pre_nest cls

  and pp_array ~preceeding nb_semis mut =
    pp_delimited_seq ~preceeding (array_delimiters mut) nb_semis

  and pp_list ~preceeding nb_semis =
    pp_delimited_seq ~preceeding (S.lbracket, S.rbracket) nb_semis

  and pp_constraint ~preceeding p ty_opt modes =
    let pre_lparen, pre_nest = Preceeding.(preceeding + tight S.lparen) in
    let p = pp ~preceeding:pre_lparen p in
    let p_with_extras =
      match ty_opt with
      | None -> with_modes ~extra_nest:pre_nest ~modes p
      | Some ty ->
        (* Fit colon at EOL if we can. *)
        let p =
          p
          ^^ pre_nest (group (break 1 ^^ S.colon) ^/^ nest 2 (Core_type.pp ty))
        in
        with_atat_modes ~extra_nest:pre_nest ~modes p
    in
    p_with_extras ^^ pre_nest (hugging ~indent:1 S.rparen)

  and pp_unpack ~preceeding ext_attrs path ty =
    let module_ = Ext_attribute.decorate S.module_ ext_attrs in
    let path =
      match path.txt with
      | None -> S.underscore
      | Some s -> string s
    in
    (* [(module M : S] stays on one line; the module type's constraints may go
       on the following lines. *)
    let preceeding, pre_nest =
      Preceeding.(preceeding + spaced ~indent:2 (S.lparen ^^ module_))
    in
    match ty with
    | None ->
      fst (Preceeding.group_with (Some preceeding) path)
      ^^ pre_nest (hugging ~indent:2 S.rparen)
    | Some mty ->
      let preceeding, _ =
        Preceeding.(
          Some preceeding + spaced ~indent:0 (path ^^ nbsp ^^ S.colon))
      in
      Module_type.pp ~preceeding mty ^^ pre_nest (hugging ~indent:2 S.rparen)

  and pp_tuple ?preceeding closed pats =
    let pre_nest = Preceeding.implied_nest preceeding in
    (* Like [;], there's no point in breaking after a [,]. *)
    let comma = Preceeding.mk S.comma nbsp in
    let comma_join a b = a ^^ pre_nest (break 0 ^^ b) in
    let pats =
      foldli
        (fun i acc pat ->
          if i = 0
          then Argument.pp_preceeded ?preceeding pp pat
          else comma_join acc (Argument.pp_preceeded ~preceeding:comma pp pat))
        empty
        pats
    in
    match closed with
    | Closed -> pats
    | Open ->
      comma_join pats (Preceeding.group_with (Some comma) S.dotdot |> fst)

  and pp_arg ~pre_nest arg = group (break 1 ^^ pre_nest (nest 2 arg))

  and pp_construct ~preceeding name arg_opt =
    let name, pre_nest =
      Preceeding.group_with preceeding (constr_longident name.txt)
    in
    match arg_opt with
    | None -> name
    | Some ([], arg_pat) -> name ^^ pp_arg ~pre_nest (pp arg_pat)
    | Some (bindings, arg_pat) ->
      name
      ^^ pp_arg
           ~pre_nest
           (parens (S.type_ ^/^ flow_map (break 1) Newtype.pp bindings)
            ^/^ pp arg_pat)

  and pp_variant ~preceeding lbl pat_o =
    let tag, pre_nest =
      Preceeding.group_with preceeding (S.bquote ^^ string lbl)
    in
    match pat_o with
    | None -> tag
    | Some pat -> tag ^^ pp_arg ~pre_nest (pp pat)

  and pp_record ~preceeding ?(unboxed = false) nb_semis closed_flag fields =
    let semi_as_term =
      let nb_fields =
        List.length fields + if closed_flag = Closed then 0 else 1
          (* underscore as extra field *)
      in
      (* [;] is used as a terminator if there are as many as there are fields *)
      nb_fields = nb_semis
    in
    let flatness = flatness_tracker () in
    let pre_lbrace, pre_nest =
      let lbrace = if unboxed then S.hash_lbrace else S.lbrace in
      Preceeding.(
        preceeding
        + mk lbrace nbsp ~indent:2 ~after_comments:(line_if_broken flatness))
    in
    let semi_as_pre = Preceeding.field_semi ~flatness in
    group
      ~flatness
      (foldli
         (fun i acc field ->
           if i = 0
           then
             (* acc = empty *)
             Record_field.pp ~preceeding:pre_lbrace pp field
           else
             acc
             ^^ break 0
             ^^ pre_nest (Record_field.pp ~preceeding:semi_as_pre pp field))
         empty
         fields
       ^^ pre_nest
            ((match closed_flag with
              | Asttypes.Open -> break 0 ^^ group (S.semi ^/^ S.underscore)
              | Closed -> empty)
             ^^ (if semi_as_term then break 0 ^^ S.semi else empty)
             ^/^ S.rbrace))
  ;;
end

(** {2 Value expressions} *)


and Expression : sig
  val pp : ?preceeding:Preceeding.t -> expression -> t
  val pp_function_parts : ?preceeding:Preceeding.t -> expression -> t * t
  val pp_exclave_parts : ?preceeding:Preceeding.t -> expression -> t * t
end = struct
  let pp_op op =
    match op.pexp_desc with
    | Pexp_ident { txt = { desc = Lident Op s; _ }; _ } -> string s
    | _ -> assert false
  ;;

  let rec needs_space_if_prefixed e =
    match e.pexp_desc with
    (* We force a space before # *)
    | Pexp_unboxed_unit
    | Pexp_unboxed_bool _
    | Pexp_unboxed_tuple _
    | Pexp_record_unboxed_product _
    | Pexp_constant
        { pconst_desc =
            ( Pconst_unboxed_float _
            | Pconst_unboxed_integer _
            | Pconst_untagged_char _ )
        ; _
        }
    (* And before < or $ *)
    | Pexp_quote _
    | Pexp_splice _
    (* As well as before other operators *)
    | Pexp_prefix_apply _
    | Pexp_add_or_sub _
    (* Or when the next token is a tilde *)
    | Pexp_tuple ({ parg_desc = Parg_labelled _; _ } :: _) -> true
    (* Need to check rhs of "infix applications" *)
    | Pexp_infix_apply { arg1 = lhs; _ }
    | Pexp_send (lhs, _)
    | Pexp_field (lhs, _)
    | Pexp_index_op { seq = lhs; _ }
    (* as well as under optional parens, since they could disappear *)
    | Pexp_parens { optional = true; exp = lhs } -> needs_space_if_prefixed lhs
    | _ -> false
  ;;

  let rec pp ?preceeding e =
    pp_desc ~preceeding e |> Attribute.attach ~attrs:e.pexp_attributes

  and opt_space_then_pp ~extra_nest e =
    extra_nest ((if needs_space_if_prefixed e then break 1 else empty) ^^ pp e)

  and pp_desc ~preceeding exp =
    let ( !! ) kw = Ext_attribute.decorate kw exp.pexp_ext_attr in
    match exp.pexp_desc with
    | Pexp_ident lid ->
      Preceeding.group_with preceeding (longident lid.txt) |> fst
    | Pexp_constant c -> Preceeding.group_with preceeding (constant c) |> fst
    | Pexp_unboxed_unit ->
      Preceeding.group_with preceeding (S.hash_lparen ^^ S.rparen) |> fst
    | Pexp_unboxed_bool b ->
      Preceeding.group_with preceeding (if b then S.hashtrue else S.hashfalse)
      |> fst
    | Pexp_let (mf, rf, vbs, body) -> pp_let ~preceeding mf rf vbs body
    | Pexp_function _ -> pp_function ~preceeding exp
    | Pexp_prefix_apply (op, arg) ->
      let op_doc = pp_op op in
      let op_req = requirement op_doc in
      let op_doc, pre_nest = Preceeding.group_with preceeding op_doc in
      let extra_nest =
        match arg.pexp_desc with
        | Pexp_constant { pconst_desc = Pconst_string (_, _, None); _ } ->
          (* The continuation lines of a string literal line up with its first
             character, as in [!"..."] format strings. *)
          let width = Requirement.to_int op_req in
          fun d -> pre_nest (nest width d)
        | _ -> pre_nest
      in
      op_doc ^^ opt_space_then_pp ~extra_nest arg
    | Pexp_add_or_sub (op, arg) ->
      let op, pre_nest = Preceeding.group_with preceeding (string op) in
      op ^^ opt_space_then_pp ~extra_nest:pre_nest arg
    | Pexp_infix_apply { op; arg1; arg2 } when is_tight_hash_op op arg2 ->
      group (pp_tight_hash_chain ?preceeding ~op arg1 arg2)
    | Pexp_infix_apply { op; arg1; arg2 } ->
      let pre_nest = Preceeding.implied_nest preceeding in
      let op_prec = Precedence.of_infix_op op in
      group
        (pp_op_apply ?preceeding ~op_prec arg1
         ^/^ pre_nest (pp_op_apply ~on_right:true ~op ~op_prec arg2))
    | Pexp_apply (e, args) -> pp_apply ~preceeding e args
    | Pexp_match (e, cases) ->
      pp_match ~preceeding ~ext_attrs:exp.pexp_ext_attr e cases
    | Pexp_try (e, cases) ->
      pp_try ~preceeding ~ext_attrs:exp.pexp_ext_attr e cases
    | Pexp_tuple elts -> pp_tuple ?preceeding elts
    | Pexp_unboxed_tuple elts ->
      let flatness = flatness_tracker () in
      group ~flatness
      @@ Parens_tuple.pp
           ~preceeding
           ~pp_elt:pp
           ~attrs:No_attributes
           Unboxed
           flatness
           elts
    | Pexp_construct (lid, arg) ->
      let lid, pre_nest =
        Preceeding.group_with preceeding @@ constr_longident lid.txt
      in
      group (lid ^?^ pre_nest @@ nest 2 (optional pp arg))
    | Pexp_variant (lbl, eo) -> pp_variant ~preceeding lbl eo
    | Pexp_record (eo, fields) ->
      pp_record ~preceeding (nb_semis exp.pexp_tokens) eo fields
    | Pexp_record_unboxed_product (eo, fields) ->
      pp_record ~preceeding ~unboxed:true (nb_semis exp.pexp_tokens) eo fields
    | Pexp_field (e, lid) -> pp_field ?preceeding e lid
    | Pexp_unboxed_field (e, lid) -> pp_field ?preceeding ~unboxed:true e lid
    | Pexp_setfield (e1, lid, e2) -> pp_setfield ?preceeding e1 lid e2
    | Pexp_array (mut, es) ->
      pp_array ~preceeding (nb_semis exp.pexp_tokens) mut es
    | Pexp_idx (ba, uas) ->
      (* FIXME: indent! *)
      Preceeding.group_with preceeding (pp_block_idx ba uas) |> fst
    | Pexp_ifthenelse (e1, e2, e3_o) ->
      pp_ifthenelse ~preceeding exp.pexp_ext_attr e1 e2 e3_o
    | Pexp_sequence (e1, e2) ->
      (* FIXME: ext_attr not at the beginning, the token synchronisation is
         going to have issues. *)
      pp ?preceeding e1 ^^ hugging (!!S.semi) ^^ hardline ^^ pp e2
    | Pexp_seq_empty e ->
      pp ?preceeding e
      ^^ hugging S.semi
      (* the following is needed if we're at the end of a record (or override)
         field for instance.

         TODO: improve. *)
      ^^ break 1
    | Pexp_while (e1, e2) ->
      let while_, pre_nest = Preceeding.group_with preceeding !!S.while_ in
      let fst_line = group (while_ ^/^ pre_nest (nest 2 (pp e1) ^/^ S.do_)) in
      fst_line
      ^^ hardline
      ^^ pre_nest (nest 2 (pp e2))
      ^^ hardline
      ^^ pre_nest S.done_
    | Pexp_for (p, e1, e2, dir, e3) ->
      let for_, pre_nest = Preceeding.group_with preceeding !!S.for_ in
      let fst_line =
        for_
        ^/^ group
              (pre_nest
               @@ nest
                    2
                    (Pattern.pp p
                     ^/^ S.equals
                     ^/^ pp e1
                     ^/^ direction dir
                     ^/^ pp e2))
        ^/^ pre_nest S.do_
      in
      group fst_line
      ^^ hardline
      ^^ pre_nest (nest 2 (pp e3))
      ^^ hardline
      ^^ pre_nest S.done_
    | Pexp_constraint (e, ct_opt, modes) ->
      pp_constraint ~preceeding e ct_opt modes
    | Pexp_coerce (e, ct1, ct2) -> pp_coerce ~preceeding e ct1 ct2
    | Pexp_send (e, lbl) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      pp ?preceeding e
      ^^ break 0
      ^^ pre_nest (S.hash ^^ break 0 ^^ string lbl.txt)
    | Pexp_new lid ->
      let new_, pre_nest = Preceeding.group_with preceeding !!S.new_ in
      group (new_ ^/^ pre_nest (longident lid.txt))
    | Pexp_setvar (lbl, e) ->
      let pre_lbl, pre_nest =
        Preceeding.group_with preceeding (string lbl.txt)
      in
      group (pre_lbl ^/^ pre_nest S.larrow) ^/^ pre_nest @@ nest 2 (pp e)
    | Pexp_override fields ->
      pp_override ~preceeding (nb_semis exp.pexp_tokens) fields
    | Pexp_letmodule (mb, body) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      let binding =
        Module_binding.pp
          ~item:false
          ?preceeding
          ~keywords:[ S.let_; S.module_ ]
          mb
        ^/^ S.in_
      in
      group binding ^^ hardline ^^ pre_nest (pp body)
    | Pexp_letexception (ec, body) ->
      let let_exn, pre_nest =
        Preceeding.group_with preceeding (group (S.let_ ^/^ !!S.exception_))
      in
      let binding =
        let pretend_flat = flatness_tracker () in
        let_exn
        ^/^ pre_nest
              (nest 2 (Extension_constructor.pp pretend_flat ec) ^/^ S.in_)
      in
      binding ^^ hardline ^^ pre_nest (pp body)
    | Pexp_assert e ->
      let assert_, pre_nest = Preceeding.group_with preceeding !!S.assert_ in
      group (assert_ ^/^ pre_nest @@ nest 2 (pp e))
    | Pexp_lazy e ->
      let lazy_, pre_nest = Preceeding.group_with preceeding !!S.lazy_ in
      group (lazy_ ^/^ pre_nest @@ nest 2 (pp e))
    | Pexp_object cs -> Class_expr.pp_structure ?preceeding exp.pexp_ext_attr cs
    | Pexp_pack (me, ty) ->
      pp_pack ~preceeding ~ext_attr:exp.pexp_ext_attr me ty
    | Pexp_dot_open (lid, e) -> pp_dot_open ~preceeding lid e
    | Pexp_let_open (od, e) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      let let_open =
        Open_declaration.pp ~item:false ?preceeding od ^/^ pre_nest S.in_
      in
      group let_open ^^ hardline ^^ pre_nest (pp e)
    | Pexp_letop lo -> Letop.pp ?preceeding lo
    | Pexp_extension ext -> Extension.pp ?preceeding ext
    | Pexp_unreachable ->
      (* Only [)], []] and [;] can come right after the [.], everything else is
         separated by some whitespace. So it's never turned into a DOTOP. *)
      Preceeding.group_with preceeding S.dot |> fst
    | Pexp_borrow e ->
      let borrow__, pre_nest = Preceeding.group_with preceeding S.borrow__ in
      group (borrow__ ^/^ pre_nest @@ nest 2 (pp e))
    | Pexp_stack e ->
      let stack__, pre_nest = Preceeding.group_with preceeding S.stack__ in
      group (stack__ ^/^ pre_nest @@ nest 2 (pp e))
    | Pexp_comprehension ce -> Comprehension.pp_expr ?preceeding ce
    | Pexp_overwrite (e1, e2) ->
      let overwrite, pre_nest =
        Preceeding.group_with preceeding !!S.overwrite__
      in
      group (overwrite ^/^ pre_nest @@ nest 2 (pp e1))
      ^/^ group
      @@ pre_nest (S.with_ ^/^ nest 2 (pp e2))
    | Pexp_quote e ->
      let preceeding, pre_nest =
        Preceeding.(preceeding + spaced S.lt_lbracket)
      in
      pp ~preceeding e ^/^ pre_nest S.rbracket_gt
    | Pexp_splice e ->
      let space = if needs_space_if_prefixed e then 1 else 0 in
      let preceeding, _ =
        Preceeding.(preceeding + tight (S.dollar ^^ break space))
      in
      pp ~preceeding e
    | Pexp_hole -> Preceeding.group_with preceeding S.underscore |> fst
    | Pexp_index_op access ->
      pp_index_op
        ~preceeding
        (nb_semis exp.pexp_tokens)
        access.kind
        access.seq
        access.op
        access.indices
        access.assign
    | Pexp_parens { exp; optional } -> pp_parens ~preceeding ~optional exp
    | Pexp_begin_end exp ->
      let begin_, pre_nest = Preceeding.group_with preceeding !!S.begin_ in
      begin_ ^?^ pre_nest (nest 2 (optional pp exp) ^?^ S.end_)
    | Pexp_list elts -> pp_list ~preceeding (nb_semis exp.pexp_tokens) elts
    | Pexp_cons (hd, tl) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      group (pp_cons ?preceeding hd ^/^ pre_nest (pp_cons ~on_right:true tl))
    | Pexp_exclave exp -> pp_exclave ?preceeding exp
    | Pexp_mode_legacy (m, ({ pexp_desc = Pexp_function _; _ } as exp)) ->
      (* [local_ fun x ->] stays on one line. *)
      let preceeding, _ =
        Preceeding.(preceeding + spaced ~indent:0 (mode_legacy m.txt))
      in
      pp ~preceeding exp
    | Pexp_mode_legacy (m, exp) ->
      let mode, pre_nest =
        Preceeding.group_with preceeding (mode_legacy m.txt)
      in
      group (mode ^/^ pre_nest @@ nest 2 (pp exp))

  and pp_exclave_parts ?preceeding exp =
    let excl, pre_nest = Preceeding.group_with preceeding S.exclave__ in
    excl, pre_nest (pp exp)

  and pp_exclave ?preceeding exp =
    let kw, exp = pp_exclave_parts ?preceeding exp in
    kw ^/^ exp

  and pp_let ~preceeding mf rf vbs body =
    let pre_nest = Preceeding.implied_nest preceeding in
    let bindings =
      Value_binding.pp_list
        ?preceeding
        vbs
        ~start:
          (S.let_
           :: match mf, rf with
              | Immutable, Nonrecursive -> []
              | Immutable, Recursive -> [ S.rec_ ]
              | Mutable, Nonrecursive -> [ S.mutable_ ]
              | Mutable, Recursive -> [ S.mutable_; S.rec_ ])
        ~add_in:true
    in
    group bindings ^^ hardline ^^ pre_nest (pp body)

  and pp_function_parts ?preceeding exp =
    match exp.pexp_desc with
    | Pexp_function ([], _, body) ->
      (* exp.pexp_ext_attr is empty in this case, we attach on the body. *)
      Function_body.pp_parts ?preceeding body
    | Pexp_function (params, constr, body) ->
      let fun_, pre_nest =
        Ext_attribute.decorate S.fun_ exp.pexp_ext_attr
        |> Preceeding.group_with preceeding
      in
      let fun_and_params =
        (* If [fun params : constr ->] doesn't fit, [->] goes on the next line.
           If [fun params : constr] still doesn't fit, so does [: constr], lined
           up with [->]. If [fun params] doesn't fit either, each parameter goes
           on its own line, starting with the first, lined up with the [->]. *)
        (* Comments right after [fun] go on their own lines. *)
        let comments_after_fun, hint =
          flush_comments
            ~pull_preceeding_comments:true
            ~ws_before:hardline
            ~ws_after:hardline
        in
        let params =
          group
            (pre_nest
               (nest
                  2
                  (vanishing_whitespace comments_after_fun (break 1)
                   ^^ separate_map (break 1) Function_param.pp params)))
        in
        let constr =
          match Function_constraint.pp constr with
          | Empty -> empty
          | constr -> pre_nest (nest 2 (break 1 ^^ group constr))
        in
        group
          (group (fun_ ^^ pre_nest (nest 2 hint) ^^ params ^^ constr)
           ^^ pre_nest (nest 2 (break 1 ^^ S.rarrow)))
      in
      let function_or_empty, cases_or_body =
        match body.pfb_desc with
        | Pfunction_body
            { pexp_desc = Pexp_exclave e; pexp_attributes = No_attributes; _ }
          ->
          (* [fun x -> exclave_] stays on one line, like [fun x -> function]. *)
          pp_exclave_parts e
        | _ -> Function_body.pp_parts body
      in
      let fun_and_function =
        group fun_and_params ^?^ pre_nest function_or_empty
      in
      group fun_and_function, pre_nest cases_or_body
    | _ -> assert false

  and pp_function ~preceeding exp =
    let indent =
      match exp.pexp_desc with
      | Pexp_function ([], _, _) -> (* no params means [function] kw *) 0
      | _ -> 2
    in
    let (fun_and_params, body) = pp_function_parts ?preceeding exp in
    group (fun_and_params ^/^ nest indent body)

  and pp_match ~preceeding ~ext_attrs e cases =
    let match_, pre_nest =
      Ext_attribute.decorate S.match_ ext_attrs
      |> group
      |> Preceeding.group_with preceeding
    in
    let cases = Case.pp_list cases in
    (* The end of the line has its own group, so that what comes before [match]
       (e.g. comments) doesn't affect its layout. *)
    match_
    ^^ group (break 1 ^^ pre_nest (nest 2 (group (pp e)) ^/^ S.with_))
    ^^ hardline
    ^^ pre_nest cases

  and pp_try ~preceeding ~ext_attrs e cases =
    let try_, pre_nest =
      Ext_attribute.decorate S.try_ ext_attrs
      |> Preceeding.group_with preceeding
    in
    let cases = Case.pp_list cases in
    group (try_ ^/^ pre_nest (nest 2 (pp e)) ^/^ pre_nest S.with_)
    ^^ hardline
    ^^ pre_nest cases

  and pp_index_op ~preceeding nb_semis kind seq op indices assign =
    let open_, close, spaces_around_indices =
      let has_quotation =
        (* Over-approximation: quotations are only problematic in the first and
           last position (because without spaces they change the way the
           opening/closing is lexed). But ... whatever. *)
        List.exists (function
          | { pexp_desc = Pexp_quote _; _ } -> true
          | _ -> false)
      in
      match kind with
      | Paren -> S.lparen, S.rparen, 0
      | Brace -> S.lbrace, S.rbrace, if has_quotation indices then 1 else 0
      | Bracket ->
        S.lbracket, S.rbracket, if has_quotation indices then 1 else 0
    in
    let indices =
      let semi_as_term = List.compare_length_with indices nb_semis = 0 in
      if semi_as_term
      then separate_map (break 1) (fun i -> pp i ^^ hugging S.semi) indices
      else separate_map (hugging S.semi ^^ break 1) pp indices
    in
    let dotop =
      match op with
      | None -> S.dot
      | Some (None, op) -> stringf ".%s" op
      | Some (Some lid, op) -> S.dot ^^ longident lid ^^ stringf ".%s" op
    in
    let pre_nest = Preceeding.implied_nest preceeding in
    let spaces_before_dot =
      match seq.pexp_desc with
      | Pexp_constant { pconst_desc = Pconst_integer (_, _, None); _ } ->
        (* An int without suffix would become a float... *)
        1
      | _ -> 0
    in
    let access =
      group
        (pp ?preceeding seq
         ^^ break spaces_before_dot
         ^^ pre_nest (group dotop ^^ open_))
      ^^ break spaces_around_indices
      ^^ pre_nest (nest 2 indices)
      ^^ break spaces_around_indices
      ^^ pre_nest close
    in
    match assign with
    | None -> group access
    | Some e ->
      let preceeding = Preceeding.spaced S.larrow in
      let assignment = pp ~preceeding e in
      group access ^^ group (break 1 ^^ pre_nest assignment)

  and pp_ifthenelse ~preceeding ?kw ext_attr e1 e2 e3_o =
    (* group the whole [if .. then .. (else if ..)* else? ..] *)
    group (pp_ite ?preceeding ?kw ext_attr e1 e2 e3_o)

  and pp_ite ?preceeding ?(kw = S.if_) ext_attr e1 e2 e3_o =
    let pre_kw =
      let decorated = Ext_attribute.decorate kw ext_attr in
      Preceeding.spaced (group decorated)
    in
    let if_cond, pre_nest =
      (* What preceeds the [if] (and comments after it) is grouped with the
         whole condition, so that it doesn't affect how the condition is laid
         out. *)
      Preceeding.group_with preceeding (group (pp ~preceeding:pre_kw e1))
    in
    let then_ = pp_if_branch S.then_ e2 in
    let else_ = optional pp_else_branch e3_o in
    group if_cond ^/^ pre_nest (then_ ^?^ else_)

  and pp_else_branch = function
    | { pexp_ext_attr = ext_attrs
      ; pexp_attributes = No_attributes
        (* we'd need to be under parens to have attrs *)
      ; pexp_desc = Pexp_ifthenelse (e1, e2, e3)
      ; _
      } -> pp_ite ~kw:(S.else_ ^/^ S.if_) ext_attrs e1 e2 e3
    | exp -> pp_if_branch S.else_ exp

  and pp_if_branch kw = function
    | { pexp_desc = Pexp_parens { exp = { pexp_desc = Pexp_tuple _; _ }; _ }
      ; _
      } as exp ->
      (* we print parenthesized branches specially, but tuples do not count as
         parenthesized branches! *)
      kw ^^ nest 2 (group (break 1 ^^ pp exp))
    | { pexp_ext_attr = { pea_attrs = No_attributes; pea_ext = None }
      ; pexp_attributes = No_attributes
      ; pexp_desc = Pexp_parens { exp = e; optional = false }
      ; _
      } ->
      group (kw ^/^ S.lparen)
      ^^ nest 2 (group (break 0 ^^ pp e ^^ hugging S.rparen))
    | exp -> group (kw ^/^ nest 2 (pp exp))

  and pp_delimited_seq ~preceeding (opn, cls) nb_semis = function
    | [] ->
      let opn, pre_nest = Preceeding.group_with preceeding opn in
      group (opn ^^ pre_nest cls)
    | elts ->
      let semi_as_term = List.compare_length_with elts nb_semis = 0 in
      let pre_opn, pre_nest =
        (* Is [~indent:2] correct for arrays? *)
        Preceeding.(preceeding + spaced opn ~indent:2)
      in
      let semi_as_pre = Preceeding.semi in
      let opn_and_elts =
        foldli
          (fun i acc elt ->
            if i = 0
            then pp ~preceeding:pre_opn elt
            else acc ^^ break 0 ^^ pre_nest @@ pp ~preceeding:semi_as_pre elt)
          empty
          elts
      in
      group
        (opn_and_elts
         ^^ pre_nest
              ((if semi_as_term then break 0 ^^ S.semi else empty) ^/^ cls))

  and pp_dot_open ~preceeding lid e =
    let lid, pre_nest = Preceeding.group_with preceeding (longident lid.txt) in
    group
    @@
    match e with
    | { pexp_ext_attr = { pea_attrs = No_attributes; pea_ext = None }
      ; pexp_attributes = No_attributes
      ; pexp_desc = Pexp_parens { exp = e; optional = false }
      ; _
      } ->
      (* I believe this will render as:
         {v
           Foo.(
             expr
           )
         v}
         when it doesn't fit, whereas if we only had the second case (which
         falls through to pp_parens) we'd get:
         {v
           Foo.
             ( expr )
         v}
         That might just be more consistent. *)
      lid
      ^^ S.dot
      ^^ S.lparen
      ^^ break 0
      ^^ pre_nest (nest 2 @@ pp e)
      ^^ hugging ~indent:2 S.rparen
    | _ -> lid ^^ S.dot ^^ pre_nest (nest 2 (break 0 ^^ pp e))

  and pp_pack ~preceeding ~ext_attr me ty =
    let lparen_module, pre_nest =
      let module_ = Ext_attribute.decorate S.module_ ext_attr in
      Preceeding.group_with preceeding (group (S.lparen ^^ module_))
    in
    let me_parts = Module_expr.as_rhs me in
    let pack_parts =
      match ty with
      | None -> me_parts
      | Some c ->
        let colon_pre = Preceeding.spaced ~indent:2 S.colon in
        Layout_module_binding.map_rhs_end
          (fun t ->
            group (t ^/^ nest 2 (Module_type.pp ~preceeding:colon_pre c)))
          me_parts
    in
    group
      (match pack_parts with
       | Single_part { equal_or_colon = _; body = me_and_ty } ->
         (* If the module expression doesn't fit, it starts on the line after
            [(module]. *)
         lparen_module
         ^/^ pre_nest (nest 2 me_and_ty ^^ hugging ~indent:2 S.rparen)
       | Three_parts { equal_or_colon = _; start; main; stop } ->
         let flatness = flatness_tracker () in
         let single_line_start = Condition.flat flatness in
         let opt_nest = nest ~vanish:single_line_start 2 in
         group ~flatness (lparen_module ^/^ pre_nest @@ opt_nest start)
         ^/^ pre_nest (opt_nest (nest 2 main ^/^ stop) ^^ hugging S.rparen))

  and pp_constraint ~preceeding e ct_opt mode_l =
    let pre_lparen, pre_nest = Preceeding.(preceeding + tight S.lparen) in
    let colon_constr =
      match ct_opt, mode_l with
      | None, No_modes -> empty (* doesn't actually happen *)
      | None, l -> group (S.colon ^/^ S.at) ^/^ nest 4 (modes l)
      | Some ct, modes ->
        Core_type.pp ~preceeding:(Preceeding.spaced S.colon) ct
        |> with_modes ~modes
    in
    group
      (pp ~preceeding:pre_lparen e
       ^/^ pre_nest (nest 1 colon_constr ^^ hugging ~indent:1 S.rparen))

  and pp_coerce ~preceeding e ct1 ct2 =
    let pre_lparen, pre_nest = Preceeding.(preceeding + tight S.lparen) in
    let lparen_e = pp ~preceeding:pre_lparen e in
    let colon_ct1 =
      optional (Core_type.pp ~preceeding:(Preceeding.spaced S.colon)) ct1
    in
    let coerce_ct2 =
      Core_type.pp ~preceeding:(Preceeding.spaced S.coerce) ct2
    in
    group
      (lparen_e
       ^/^ pre_nest
             (nest 1 (colon_ct1 ^?^ coerce_ct2) ^^ hugging ~indent:1 S.rparen))

  and pp_override ~preceeding nb_semis fields =
    let semi_as_term = List.compare_length_with fields nb_semis = 0 in
    let field (lbl, eo) =
      string lbl.txt
      ^^ (match eo with
          | None -> empty
          | Some e -> break 1 ^^ S.equals ^/^ pp e)
    in
    let fields =
      if semi_as_term
      then
        separate_map (break 1) (fun elt -> field elt ^^ hugging S.semi) fields
      else separate_map (hugging S.semi ^^ break 1) field fields
    in
    let lbrace_lt, pre_nest = Preceeding.group_with preceeding S.lbrace_lt in
    group (lbrace_lt ^?^ pre_nest (nest 2 fields ^?^ S.gt_rbrace))

  and pp_array ~preceeding nb_semis mut elts =
    pp_delimited_seq ~preceeding (array_delimiters mut) nb_semis elts

  and pp_list ~preceeding nb_semis elts =
    pp_delimited_seq ~preceeding (S.lbracket, S.rbracket) nb_semis elts

  and pp_block_idx block_access unboxed_accesses =
    parens
      (Block_access.pp block_access
       ^^ separate_map
            (break 0)
            (fun (Uaccess_unboxed_field lid) -> S.dothash ^^ longident lid.txt)
            unboxed_accesses)

  and pp_tuple ?preceeding elts =
    let pre_nest = Preceeding.implied_nest preceeding in
    (* Like [;], there's no point in breaking after a [,]. *)
    let comma = Preceeding.mk S.comma nbsp in
    foldli
      (fun i acc exp ->
        if i = 0
        then Argument.pp_preceeded ?preceeding pp exp
        else
          acc
          ^^ break 0
          ^^ pre_nest
          @@ Argument.pp_preceeded ~preceeding:comma pp exp)
      empty
      elts

  and pp_parens ~preceeding ~optional exp =
    let flatness = flatness_tracker () in
    group ~flatness
    @@
    match exp.pexp_desc with
    | Pexp_tuple elts ->
      Parens_tuple.pp
        ~preceeding
        ~pp_elt:pp
        (if optional then Optional else Regular)
        flatness
        ~attrs:exp.pexp_attributes
        elts
    | _ ->
      let indent =
        (* Special case which reproduces inconsistencies in oxcamlformat's
           output. *)
        match exp.pexp_desc with
        | Pexp_function ([], _, _) -> 2
        | Pexp_function _ -> 0
        | _ -> 1
      in
      let before, after =
        (* No break? *)
        if optional
        then
          let cond = Condition.flat flatness in
          opt_token cond "(", hugging ~indent (opt_token cond ")")
        else S.lparen, hugging ~indent S.rparen
      in
      let before, pre_nest = Preceeding.(preceeding + tight before ~indent) in
      pp ~preceeding:before exp ^^ pre_nest after

  and pp_apply ~preceeding e args =
    let f = pp ?preceeding e in
    let pre_nest = Preceeding.implied_nest preceeding in
    Application.pp ~extra_nest:pre_nest f args

  and pp_op_apply ?preceeding ?(on_right = false) ?op ~op_prec arg =
    let default = function
      | None ->
        assert (not on_right);
        pp ?preceeding arg
      | Some op ->
        assert (Option.is_none preceeding);
        let op = pp_op op in
        match arg.pexp_desc with
        | Pexp_letop _
        | Pexp_letexception _
        | Pexp_letmodule _
        | Pexp_ifthenelse _
        | Pexp_let _
        | Pexp_match _
        | Pexp_sequence _
        | Pexp_try _
        | Pexp_let_open _ ->
          (* These are the last elements of the chain (otherwise they'd be under
             parens), we reproduce ocamlformat's choice of not indenting in
             those case. *)
          group (op ^/^ pp arg)
        | _ -> pp ~preceeding:(Preceeding.spaced op) arg
    in
    match arg.pexp_desc with
    | Pexp_apply (f, args) when on_right ->
      let op = Option.get op in
      (match op.pexp_desc with
       | Pexp_ident { txt = { desc = Lident Op ":="; _ }; _ } ->
         (* ":=" should be laid out like "<-", not like a regular infix op. *)
         default (Some op)
       | _ ->
         (* N.B. the app is not under parentheses, that's why this is valid! (we
            are not dropping attributes or anything) *)
         let op = pp_op op in
         let app_indent =
           Requirement.to_int (requirement op) + 1 (* space *) + 2 (* indent *)
         in
         let f = pp ~preceeding:(Preceeding.spaced op) f in
         Application.pp ~indent:app_indent f args
         |> Attribute.attach ~attrs:arg.pexp_attributes)
    | Pexp_function _ when on_right ->
      let op = pp_op (Option.get op) in
      let op_pre = Preceeding.spaced op ~indent:0 (* ! *) in
      let kw_and_params, body = pp_function_parts ~preceeding:op_pre arg in
      group (kw_and_params ^/^ body)
      |> Attribute.attach ~attrs:arg.pexp_attributes
    | Pexp_infix_apply { op = next_op; arg1; arg2 } ->
      let next_op_prec = Precedence.of_infix_op next_op in
      if op_prec <> next_op_prec
      then default op
      else (
        let pre_nest = Preceeding.implied_nest preceeding in
        pp_op_apply ?preceeding ?op ~op_prec arg1
        ^/^ pre_nest
              (pp_op_apply ~on_right:true ~op:next_op ~op_prec:next_op_prec arg2
               |> Attribute.attach ~attrs:arg.pexp_attributes))
    | _ -> default op

  (* js_of_ocaml's [##] and [##.]: no spaces, as in [x##.y##z]. *)
  and is_tight_hash_op op arg2 =
    match op.pexp_desc, arg2 with
    | ( Pexp_ident { txt = { desc = Lident (Op s); _ }; _ }
      , { pexp_desc = Pexp_ident { txt = { desc = Lident (Str _); _ }; _ }
        ; pexp_attributes = No_attributes
        ; _
        } ) -> String.starts_with ~prefix:"#" s
    | _ -> false

  (* As for other infix operators, a chain that doesn't fit has one operator at
     the start of each line. *)
  and pp_tight_hash_chain ?preceeding ~op arg1 arg2 =
    let pre_nest = Preceeding.implied_nest preceeding in
    let lhs =
      match arg1 with
      | { pexp_desc = Pexp_infix_apply { op; arg1; arg2 }
        ; pexp_attributes = No_attributes
        ; _
        }
        when is_tight_hash_op op arg2 ->
        pp_tight_hash_chain ?preceeding ~op arg1 arg2
      | _ -> pp ?preceeding arg1
    in
    lhs
    ^^ break 0
    ^^ pre_nest (pp ~preceeding:(Preceeding.tight (pp_op op)) arg2)

  and pp_cons ?preceeding ?(on_right = false) lst =
    match lst.pexp_desc with
    | Pexp_cons (hd, tl) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      pp_cons ?preceeding ~on_right hd
      ^/^ pre_nest
            (pp_cons ~on_right:true tl
             |> Attribute.attach ~attrs:lst.pexp_attributes)
    | _ ->
      let preceeding =
        if on_right
        then (
          assert (Option.is_none preceeding);
          Some (Preceeding.spaced S.cons))
        else preceeding
      in
      pp ?preceeding lst

  and pp_variant ~preceeding lbl eo =
    let constr = S.bquote ^^ string lbl in
    let arg = optional pp eo in
    let constr, pre_nest = Preceeding.group_with preceeding constr in
    group (constr ^?^ pre_nest @@ nest 2 arg)

  and pp_record ~preceeding ?(unboxed = false) nb_semis expr_opt fields =
    let semi_as_term = List.compare_length_with fields nb_semis = 0 in
    let flatness = flatness_tracker () in
    let opening_tok, pre_nest =
      let lbrace = if unboxed then S.hash_lbrace else S.lbrace in
      Preceeding.(
        preceeding
        + mk lbrace nbsp ~indent:2 ~after_comments:(line_if_broken flatness))
    in
    let first_part, nest_first_field, first_pre =
      match expr_opt with
      | None -> empty, Fun.id, Some opening_tok
      | Some e ->
        ( group (pp ~preceeding:opening_tok e ^/^ pre_nest @@ nest 2 S.with_)
        , (fun f -> pre_nest @@ nest 2 f)
        , None )
    in
    let semi_as_pre = Preceeding.field_semi ~flatness in
    let first_part_and_fields =
      foldli
        (fun i acc field ->
          if i = 0
          then
            acc
            ^?^ nest_first_field
                  (Record_field.pp ?preceeding:first_pre pp field)
          else
            acc
            ^^ break 0
            ^^ pre_nest
            @@ Record_field.pp ~preceeding:semi_as_pre pp field)
        first_part
        fields
    in
    group
      ~flatness
      (first_part_and_fields
       ^/^ pre_nest ((if semi_as_term then S.semi else empty) ^?^ S.rbrace))

  and pp_field ?preceeding ?(unboxed = false) e lid =
    let dot = if unboxed then S.dothash else S.dot in
    let pre_nest = Preceeding.implied_nest preceeding in
    let space =
      match e.pexp_desc with
      | Pexp_constant { pconst_desc = Pconst_integer (_, _, None); _ } ->
        (* We need a space here otherwise this would lex as an invalid literal.
           *)
        nbsp
      | _ -> empty
    in
    group (pp ?preceeding e ^^ space ^^ dot ^^ pre_nest (longident lid.txt))

  and pp_setfield ?preceeding e1 lid e2 =
    let pre_nest = Preceeding.implied_nest preceeding in
    let access = pp_field ?preceeding e1 lid in
    let assignment = pp ~preceeding:(Preceeding.spaced S.larrow) e2 in
    group (access ^/^ pre_nest assignment)
  ;;
end

and Record_field : sig
  val pp : ?preceeding:Preceeding.t -> ('a -> t) -> 'a record_field -> t
end = struct
  let pp ?preceeding pp_value rf =
    let name, pre_nest =
      Preceeding.group_with preceeding (longident rf.field_name.txt)
    in
    (* A [: type] that doesn't fit on the line lines up with the name. *)
    let typ = optional (fun v -> group @@ Type_constraint.pp v) rf.typ in
    let equals, value =
      match rf.value with
      | None -> empty, empty
      | Some v -> S.equals, nest 2 (pp_value v)
    in
    group
      (flow (break 1) [ name; pre_nest typ; pre_nest equals; pre_nest value ])
  ;;
end

and Block_access : sig
  val pp : block_access -> t
end = struct
  let pp = function
    | Baccess_field lid -> S.dot ^^ longident lid.txt
    | Baccess_block (mut, e) ->
      S.dot
      ^^ (match mut with
          | Immutable -> string "idx_imm"
          | Mutable -> string "idx_mut")
      ^^ parens (Expression.pp e)
  ;;
end

and Application : sig
  val pp
    :  ?extra_nest:(Document.t -> Document.t)
    -> ?indent:int
    -> t
    -> expression argument list
    -> t
end = struct
  let is_function p =
    match p.pexp_desc with
    | Pexp_parens
        { optional = false
        ; exp =
            ( { pexp_desc = Pexp_function _; _ }
            | { pexp_desc =
                  Pexp_mode_legacy (_, { pexp_desc = Pexp_function _; _ })
              ; pexp_attributes = No_attributes
              ; _
              } )
        } -> true
    | _ -> false
  ;;

  let pp_function_parts ?app_prefix_flatness ?lbl exp =
    match exp.pexp_desc with
    | Pexp_parens { exp = fun_exp; optional = false } ->
      let (fun_and_params, body) =
        match fun_exp.pexp_desc with
        | Pexp_mode_legacy (m, fun_exp) ->
          (* [~f:(local_ fun x ->] *)
          let preceeding = Preceeding.spaced ~indent:0 (mode_legacy m.txt) in
          Expression.pp_function_parts ~preceeding fun_exp
        | _ -> Expression.pp_function_parts fun_exp
      in
      let first_part =
        optional (stringf "~%s:") lbl ^^ S.lparen ^^ fun_and_params
      in
      ( first_part
      , group
          (nest
             ?vanish:(Option.map Condition.flat app_prefix_flatness)
             2
             (break 1 ^^ body)
           ^^ hugging S.rparen)
        |> Attribute.attach ~attrs:exp.pexp_attributes )
    | _ -> assert false
  ;;

  let pp_arg_parts ?app_prefix_flatness arg =
    match arg.parg_desc with
    | Parg_unlabelled
        { legacy_modes = No_modes
        ; arg
        ; typ_constraint = None
        ; modes = No_modes
        }
      when is_function arg -> pp_function_parts ?app_prefix_flatness arg
    | Parg_labelled
        { optional = false
        ; legacy_modes = No_modes
        ; name
        ; maybe_punned = Some arg
        ; typ_constraint = None
        ; modes = No_modes
        ; default = None
        }
      when is_function arg ->
      pp_function_parts ?app_prefix_flatness ~lbl:name arg
    | _ -> Argument.pp Expression.pp arg, empty
  ;;

  let pp_last_arg app_prefix_flatness arg =
    let p1, p2 = pp_arg_parts ~app_prefix_flatness arg in
    [ p1 ], p2
  ;;

  let pp_arg arg =
    let p1, p2 = pp_arg_parts arg in
    p1 ^^ p2
  ;;

  let rec pp_args app_prefix_flatness = function
    | [] -> assert false
    | [ arg ] -> pp_last_arg app_prefix_flatness arg
    | arg :: args ->
      let args, trailing = pp_args app_prefix_flatness args in
      pp_arg arg :: args, trailing
  ;;

  let pp ?(extra_nest = Fun.id) ?(indent = 2) f args =
    let app_prefix_flatness = flatness_tracker () in
    let args, trailing = pp_args app_prefix_flatness args in
    let args = separate (break 1) args in
    group ~flatness:app_prefix_flatness (f ^/^ extra_nest @@ nest indent args)
    ^^ (* N.B. the 2 (instead of [indent]) below is to reproduce ocamlformat's
          behavior when the arguments are on the same line as [f]. When they are
          on lines of their own, the body of a trailing function is indented
          relative to them. *)
       extra_nest
    @@ nest
         2
         (nest
            ~vanish:(Condition.flat app_prefix_flatness)
            (max 0 (indent - 2))
            trailing)
  ;;
end

and Case : sig
  val pp_list : case list -> t
end = struct
  let pp_guard = function
    | None -> empty
    | Some e -> Expression.pp ~preceeding:(Preceeding.spaced S.when_) e
  ;;

  (* we only nest the pattern, not the pipes (there might be several due to
     or-patterns). *)
  let pp_pattern pipe p =
    let rec split_top_or ~cmt_before p =
      match p.ppat_desc with
      | Ppat_or (p1, p2) ->
        (* N.B. we're sure there's no attribute here, one needs parens to attach
           an attribute to an or pattern in ocaml. So the attribute would be on
           a Ppat_parens above the Ppat_or. *)
        split_top_or ~cmt_before p1
        @ split_top_or
            ~cmt_before:(comment_attached_to_first_child p.ppat_tokens)
            p2
      | _ -> [ cmt_before, p ]
    in
    let pipe_pre = Some (Preceeding.mk S.pipe nbsp) in
    let first_pre = if pipe then pipe_pre else None in
    split_top_or ~cmt_before:false p
    |> List.mapi (fun i (cmt_before, pat) ->
      let preceeding = if i = 0 then first_pre else pipe_pre in
      cmt_before, Pattern.pp ?preceeding pat)
    |> or_alternatives
  ;;

  let pp { pc_lhs; pc_guard; pc_rhs; pc_tokens; pc_loc = _ } =
    let pipe = starts_with_pipe pc_tokens in
    let guarded_pat =
      prefix (group (pp_pattern pipe pc_lhs)) (pp_guard pc_guard)
    in
    let body = Expression.pp pc_rhs in
    let _, pulling_hint =
      flush_comments
        ~pull_preceeding_comments:true
        ~ws_before:(break 1)
        ~ws_after:empty
    in
    group
      ((* We try to put things on the same line as what preceeds if they fit. It
          is expected/intended that the layout sometimes degrades to
          {v
           | Some Long Pattern
             -> Some short_expr
          v}
          However, the whole "fit at the EOL if possible" doesn't play well with
          the stability of comments. [pulling_hint] is here to make sure that in
          presence of comments after the arrow the layout degrades to one of
          {v
           | Pat ->
             (* cmt *) expr
           | Pat ->
             (* cmt *)
             expr
           | Pat
             ->
             (* cmt *)
             expr
          v}
          but never to
          {v
           | Pat
             ->
             (* cmt *) expr
          v}
          Likewise for comments before the arrow.

          Beware: [pulling_hint] is shared in both places, which is fine as we
          do not care whether comments were "flushed" or not. But if one ever
          happens to care, it should be noted that the [Condition.t] will be
          true whenever a comment appears in either place... *)
       group
         (guarded_pat ^^ nest 2 pulling_hint)
       ^^ group (break 1 ^^ nest 2 S.rarrow)
       ^^ group (nest 2 (pulling_hint ^/^ body)))
  ;;

  let pp_list = separate_map (break 1) pp
end

and Letop : sig
  val pp : ?preceeding:Preceeding.t -> letop -> t
end = struct
  let pp ?preceeding { let_; ands; body } =
    let pre_nest = Preceeding.implied_nest preceeding in
    Binding_op.pp_list ?preceeding (let_ :: ands)
    ^^ hardline
    ^^ pre_nest
    @@ Expression.pp body
  ;;
end

and Binding_op : sig
  val pp_list : ?preceeding:Preceeding.t -> binding_op list -> t
end = struct
  let pp ?(add_in = false) ?preceeding { pbop_op; pbop_binding; pbop_loc = _ } =
    Value_binding.pp
      ~item:false
      ?preceeding
      ~start:[ string pbop_op.txt ]
      pbop_binding
      ~add_in
  ;;

  let rec pp_list ?preceeding = function
    | [] -> empty
    | [ bop ] -> pp ?preceeding ~add_in:true bop
    | bop :: bops -> pp ?preceeding bop ^/^ pp_list bops
  ;;
end

and Argument : sig
  val pp : ('a -> t) -> 'a argument -> t

  val pp_preceeded
    :  ?preceeding:Preceeding.t
    -> (?preceeding:Preceeding.t -> 'a -> t)
    -> 'a argument
    -> t
end = struct
  let had_parens arg =
    List.exists (Tokens.is_token ~which:LPAREN) arg.parg_tokens
  ;;

  let single_or_multi_token tokens ~optional name =
    match
      List.find_map
        (function
          | Tokens.{ desc = Token (LABEL _, _); _ } ->
            Some (stringf "~%s:" name)
          | Tokens.{ desc = Token (OPTLABEL _, _); _ } ->
            Some (stringf "?%s:" name)
          | _ -> None)
        tokens
    with
    | Some doc -> doc
    | None -> (if optional then S.qmark else S.tilde) ^^ string name ^^ S.colon
  ;;

  let pp_generic
    ?preceeding
    ?default
    ?(default_indent = 2)
    legacy_modes
    arg_doc
    typ_constraint
    at_modes
    =
    let typ_and_modes =
      optional Type_constraint.pp typ_constraint |> with_modes ~modes:at_modes
    in
    let pre_arg_ty_modes, pre_nest =
      Preceeding.group_with
        preceeding
        (modes_legacy legacy_modes ^?^ arg_doc ^?^ typ_and_modes)
    in
    match default with
    | None -> pre_arg_ty_modes
    | Some d ->
      flow (* try to fit as much as possible on the line before breaking *)
        (break 1)
        [ pre_arg_ty_modes
        ; S.equals
        ; pre_nest @@ nest default_indent (Expression.pp d)
        ]
  ;;

  let pp pp_arg arg =
    let parenthesize ?indent doc =
      if had_parens arg then parens ?indent doc else doc
    in
    group
    @@
    match arg.parg_desc with
    | Parg_unlabelled
        { legacy_modes = No_modes
        ; arg
        ; typ_constraint = None
        ; modes = No_modes
        } -> parenthesize (pp_arg arg)
    | Parg_unlabelled { legacy_modes; arg; typ_constraint; modes } ->
      parens (pp_generic legacy_modes (pp_arg arg) typ_constraint modes)
    | Parg_labelled
        { optional
        ; legacy_modes
        ; name : string
        ; maybe_punned = None
        ; typ_constraint
        ; modes
        ; default
        ;
        } ->
      (if optional then S.qmark else S.tilde)
      ^^ (* Indented to line up with what follows [~(] or [?(], except for the
            default value. *)
         parenthesize
           ~indent:2
           (pp_generic
              legacy_modes
              (string name)
              typ_constraint
              modes
              ?default
              ~default_indent:1)
    | Parg_labelled
        { optional
        ; legacy_modes
        ; name : string
        ; maybe_punned = Some a
        ; typ_constraint
        ; modes
        ; default
        ;
        } ->
      single_or_multi_token arg.parg_tokens ~optional name
      ^^ break 0
      ^^ nest 2
      @@ parenthesize
           (pp_generic legacy_modes (pp_arg a) typ_constraint modes ?default)
  ;;

  let pp_preceeded
    ?preceeding
    (pp_preceeded_arg : ?preceeding:Preceeding.t -> _)
    arg
    =
    let parenthesize fst_tok =
      let lparen, rparen, indent =
        if had_parens arg
        then S.lparen, hugging ~indent:3 (group (break 0 ^^ S.rparen)), 3
        else empty, empty, 2
      in
      let pre, pre_nest =
        Preceeding.(preceeding + tight (fst_tok ^^ break 0 ^^ lparen) ~indent)
      in
      pre, pre_nest rparen
    in
    group
    @@
    match arg.parg_desc with
    | Parg_unlabelled
        { legacy_modes = No_modes
        ; arg
        ; typ_constraint = None
        ; modes = No_modes
        } -> pp_preceeded_arg ?preceeding arg
    | Parg_unlabelled { legacy_modes; arg; typ_constraint; modes } ->
      let lpre, pre_nest = Preceeding.(preceeding + tight S.lparen) in
      pp_generic
        ~preceeding:lpre
        legacy_modes
        (pp_preceeded_arg arg)
        typ_constraint
        modes
      ^^ pre_nest (hugging ~indent:1 S.rparen)
    | Parg_labelled
        { optional
        ; legacy_modes
        ; name : string
        ; maybe_punned = None
        ; typ_constraint
        ; modes
        ; default
        ;
        } ->
      let pre, post = parenthesize (if optional then S.qmark else S.tilde) in
      pp_generic
        ~preceeding:pre
        legacy_modes
        (string name)
        typ_constraint
        modes
        ?default
      ^^ post
    | Parg_labelled
        { optional
        ; legacy_modes
        ; name : string
        ; maybe_punned = Some a
        ; typ_constraint
        ; modes
        ; default
        ;
        } ->
      let pre, post =
        parenthesize (single_or_multi_token arg.parg_tokens ~optional name)
      in
      pp_generic
        ~preceeding:pre
        legacy_modes
        (pp_preceeded_arg a)
        typ_constraint
        modes
        ?default
      ^^ post
  ;;
end

and Parens_tuple : sig
  type parens_kind =
    | Optional
    | Regular
    | Unboxed

  (** Parenthesized tuples, of expressions or patterns. *)
  val pp
    :  preceeding:Preceeding.t option
    -> attrs:attributes
    -> ?closed:bool
    -> pp_elt:(?preceeding:Preceeding.t -> 'a -> t)
    -> parens_kind
    -> flatness
    -> 'a argument list
    -> t
end = struct
  type parens_kind =
    | Optional
    | Regular
    | Unboxed

  let pp ~preceeding ~attrs ?(closed = true) ~pp_elt kind flatness elts =
    let is_flat = Condition.flat flatness in
    let space_when_multiline = group (vanishing_whitespace is_flat nbsp) in
    let lparen, comma_aligner, rparen =
      match kind with
      | Optional -> opt_token is_flat "(", empty, opt_token is_flat ")"
      | Regular -> S.lparen, empty, S.rparen
      | Unboxed -> S.hash_lparen, space_when_multiline, S.rparen
    in
    let indent = if kind = Unboxed then 3 else 2 in
    let lparen, pre_nest =
      (* NB. indent is not guessed correctly by [Preceeding] when given optional
         tokens. *)
      Preceeding.(preceeding + tight (lparen ^^ space_when_multiline) ~indent)
    in
    (* Like [;], there's no point in breaking after a [,]. *)
    let comma = Preceeding.mk (comma_aligner ^^ S.comma) nbsp in
    let join a b = a ^^ break 0 ^^ pre_nest b in
    let elts =
      foldli
        (fun i acc elt ->
          if i = 0
          then Argument.pp_preceeded ~preceeding:lparen pp_elt elt
          else join acc (Argument.pp_preceeded ~preceeding:comma pp_elt elt))
        empty
        elts
    in
    let elts =
      if closed
      then elts
      else join elts (Preceeding.group_with (Some comma) S.dotdot |> fst)
    in
    Attribute.attach ~extra_nest:pre_nest ~attrs elts
    ^^ pre_nest
         (hugging ~indent (group (space_when_multiline ^^ break 0 ^^ rparen)))
  ;;
end

and Newtype : sig
  val pp : bound_ty_var -> t
end = struct
  let pp { pbtv_name; pbtv_kind; pbtv_tokens; _ } =
    let needs_parens =
      List.exists (Tokens.is_token ~which:LPAREN) pbtv_tokens
    in
    let name = string pbtv_name.txt in
    match pbtv_kind with
    | None -> name
    | Some jkind ->
      let doc = name ^/^ S.colon ^/^ Jkind_annotation.pp jkind in
      if needs_parens then parens doc else doc
  ;;
end

and Function_param : sig
  val pp : function_param -> t
end = struct
  let pp_desc = function
    | Pparam_val arg -> Argument.pp Pattern.pp arg
    | Pparam_newtype newtype -> parens (S.type_ ^/^ Newtype.pp newtype)
    | Pparam_newtypes lst ->
      parens (S.type_ ^/^ separate_map (break 1) Newtype.pp lst)
  ;;

  let pp fp = pp_desc fp.pparam_desc
end

and Function_body : sig
  (** [pp_parts (Pfunction_cases _)] is ["function", cases]
      [pp_parts (Pfunction_body e)] is [<empty>, e] *)
  val pp_parts : ?preceeding:Preceeding.t -> function_body -> t * t

  val as_rhs : function_body -> Layout_module_binding.rhs
end = struct
  let pp_cases ?preceeding cases ext_attrs =
    let pre_function_, pre_nest =
      Preceeding.group_with
        preceeding
        (Ext_attribute.decorate S.function_ ext_attrs)
    in
    pre_function_, pre_nest (softest_line ^^ Case.pp_list cases)
  ;;

  let pp_parts ?preceeding fb =
    match fb.pfb_desc with
    | Pfunction_body e -> empty, Expression.pp ?preceeding e
    | Pfunction_cases (ext_attrs, cases) -> pp_cases ?preceeding cases ext_attrs
  ;;

  let as_rhs fb =
    match fb.pfb_desc with
    | Pfunction_body _ -> assert false (* can't be on value binding rhs *)
    | Pfunction_cases (ext_attrs, cases) ->
      let kw, cases = pp_cases cases ext_attrs in
      Layout_module_binding.Three_parts
        { equal_or_colon = S.equals; start = kw; main = cases; stop = empty }
  ;;
end

and Type_constraint : sig
  val pp : type_constraint -> t
end = struct
  (* A [:] or [:>] stays with the type that follows it: if they don't fit, they
     go on the next line together. *)
  let with_type punct ct =
    (* [Preceeding] lays out comments between [punct] and the type. *)
    Core_type.pp ct
    |> Preceeding.group_with (Some (Preceeding.mk punct nbsp))
    |> fst
  ;;

  let pp = function
    | Pconstraint ct -> with_type S.colon ct
    | Pcoerce (None, ct) -> with_type S.coerce ct
    | Pcoerce (Some ct1, ct2) ->
      with_type S.colon ct1 ^/^ with_type S.coerce ct2
  ;;
end

and Function_constraint : sig
  val pp : function_constraint -> t
end = struct
  let pp fc =
    optional Type_constraint.pp fc.ret_type_constraint
    |> with_modes ~modes:fc.ret_mode_annotations
  ;;
end

and Comprehension : sig
  val pp_expr : ?preceeding:Preceeding.t -> comprehension_expression -> t
end = struct
  let pp_iterator = function
    | Pcomp_range { start; stop; direction = dir } ->
      S.equals ^/^ Expression.pp start ^/^ direction dir ^/^ Expression.pp stop
    | Pcomp_in e -> S.in_ ^/^ Expression.pp e
  ;;

  let pp_clause_binding
    { pcomp_cb_mode = m_opt
    ; pcomp_cb_pattern = p
    ; pcomp_cb_iterator = it
    ; pcomp_cb_attributes = attrs
    ; pcomp_cb_tokens = _
    ; pcomp_cb_loc = _
    }
    =
    Attribute.pp_list attrs
    ^?^ optional (fun m -> mode_legacy m.txt ^^ break 1) m_opt
    ^^ Pattern.pp p
    ^/^ pp_iterator it
  ;;

  let pp_clause = function
    | Pcomp_for l ->
      group
        (S.for_
         ^/^ separate_map (break 1 ^^ S.and_ ^^ break 1) pp_clause_binding l)
    | Pcomp_when e -> group (S.when_ ^/^ Expression.pp e)
  ;;

  let pp ?preceeding c =
    let pre_nest = Preceeding.implied_nest preceeding in
    Expression.pp ?preceeding c.pcomp_body
    ^/^ pre_nest (separate_map (break 1) pp_clause c.pcomp_clauses)
  ;;

  let pp_expr ?preceeding e =
    let left, right, c =
      match e with
      | Pcomp_list_comprehension c -> S.lbracket, S.rbracket, c
      | Pcomp_array_comprehension (mut, c) ->
        let left, right = array_delimiters mut in
        left, right, c
    in
    let left_pre, pre_nest = Preceeding.(preceeding + spaced left ~indent:2) in
    pp ~preceeding:left_pre c ^/^ pre_nest right
  ;;
end

(** {2 Value descriptions} *)


and Value_description : sig
  val pp : value_description -> t
end = struct
  let pp_type flatness ct =
    match Core_type.Arrow.components ct with
    | None -> Core_type.pp ~preceeding:(Preceeding.spaced S.colon) ct
    | Some (poly_params, args, ret) ->
      Core_type.Arrow.pp_for_descr
        flatness
        poly_params
        args
        ~pp_rhs:(Core_type.Arrow.pp_ret_ty ret)
      |> Attribute.attach ~attrs:ct.ptyp_attributes
  ;;

  let pp_prim_name s =
    if List.exists (String.contains s) [ ' '; '\n' ]
    then fancy_string "{|%s|}" s
    else stringf "%S" s
  ;;

  let pp
    { pval_pre_doc
    ; pval_ext_attrs
    ; pval_poly
    ; pval_name
    ; pval_type
    ; pval_modalities
    ; pval_prim
    ; pval_attributes
    ; pval_post_doc
    ; pval_loc = _
    ; pval_tokens = _
    ;
    }
    =
    let kw =
      match pval_prim with
      | [] -> S.val_
      | _ -> S.external_
    in
    let kw =
      group
        (Ext_attribute.decorate kw pval_ext_attrs
         ^?^ if pval_poly then S.poly__ else empty)
    in
    let flatness = flatness_tracker () in
    group
      ~flatness
      (group (kw ^/^ str_or_op pval_name.txt)
       ^/^ nest
             2
             (with_modalities
                ~modalities:pval_modalities
                (pp_type flatness pval_type)
              ^?^
              match pval_prim with
              | [] -> empty
              | ps ->
                group (S.equals ^/^ separate_map (break 1) pp_prim_name ps)))
    |> Attribute.attach ~item:true ~attrs:pval_attributes
    |> Doc.attach ?pre_doc:pval_pre_doc ?post_doc:pval_post_doc
  ;;
end

(** {2 Type declarations} *)


and Record : sig
  val pp_decl : ?unboxed:bool -> label_declaration list -> t
end = struct
  let pp_field
    ?preceeding
    { pld_name
    ; pld_mutable
    ; pld_global
    ; pld_modalities
    ; pld_type
    ; pld_attributes
    ; pld_doc
    ; pld_loc = _
    ; pld_tokens = _
    }
    =
    let mut_or_glob =
      match pld_mutable, pld_global with
      | Immutable, false -> empty
      | Mutable, false -> S.mutable_
      | Immutable, true -> S.global__
      | Mutable, true -> assert false
    in
    let fld_name_colon =
      group @@ mut_or_glob ^?^ string pld_name.txt ^/^ S.colon
    in
    let typ_and_modalities =
      Core_type.pp pld_type |> with_modalities ~modalities:pld_modalities
    in
    (* The whole field goes in the group of the preceeding [{] or [;], so that
       comments after those don't affect the field's layout. *)
    let field, _ =
      Preceeding.group_with
        preceeding
        (Attribute.attach
           ~attrs:pld_attributes
           (group (fld_name_colon ^/^ nest 2 typ_and_modalities)))
    in
    (* A docstring that doesn't fit after the field lines up with the [;]. *)
    group (field ^?^ optional Doc.pp pld_doc)
  ;;

  let pp_decl ?(unboxed = false) lbls =
    let maybe_trailing_semi, lbls =
      List.fold_left_map
        (fun preceding_tok lbl ->
          let next_tok =
            if List.exists is_semi lbl.pld_tokens then S.semi else empty
          in
          let preceeding =
            Preceeding.mk preceding_tok nbsp ~indent:2 ~after_comments:hardline
          in
          next_tok, group (pp_field ~preceeding lbl))
        (if unboxed then S.hash_lbrace else S.lbrace)
        lbls
    in
    group (separate hardline lbls ^?^ maybe_trailing_semi ^?^ S.rbrace)
  ;;
end

and Constructor_arguments : sig
  val pp : constructor_arguments -> t
end = struct
  let pp_one
    { pca_global; pca_modalities; pca_type; pca_loc = _; pca_tokens = _ }
    =
    (if pca_global then S.global__ else empty) ^?^ Core_type.pp pca_type
    |> with_modalities ~modalities:pca_modalities
  ;;

  let pp = function
    | Pcstr_tuple args ->
      separate_map (break 1 ^^ S.star ^^ break 1) pp_one args
    | Pcstr_record lbls -> Record.pp_decl lbls
  ;;
end

and Type_param : sig
  val pp : ?preceeding:Preceeding.t -> ptype_param -> t
end = struct
  let var_inj_as_single_token =
    (* C.f. rule [type_variance] in the grammar. *)
    List.exists (function
      | Tokens.{ desc = Token ((PREFIXOP _ | INFIXOP2 _), _); _ } -> true
      | _ -> false)
  ;;

  let pp_infos tokens =
    Asttypes.(
      function
      | NoVariance, NoInjectivity -> empty
      | Covariant, NoInjectivity -> S.plus
      | Contravariant, NoInjectivity -> S.minus
      | NoVariance, Injective -> S.bang
      | Covariant, Injective ->
        (* N.B. we're normalizing here, in practice the order between variance
           and injectivity is not fixed. *)
        if var_inj_as_single_token tokens then string "!+" else S.bang ^^ S.plus
      | Contravariant, Injective ->
        if var_inj_as_single_token tokens
        then string "!-"
        else S.bang ^^ S.minus
      | Bivariant, NoInjectivity -> string "+-"
      | Bivariant, Injective -> string "!+-"
      (* always lexed as a single token *))
  ;;

  let pp
    ?preceeding
    { ptp_name; ptp_attributes; ptp_jkind; ptp_infos; ptp_tokens }
    =
    let preceeding =
      match pp_infos ptp_tokens ptp_infos with
      | Empty -> preceeding
      | infos -> Some (fst Preceeding.(preceeding + tight infos))
    in
    match ptp_name with
    | None -> Core_type.pp_any ?preceeding ~attrs:ptp_attributes ptp_jkind
    | Some s -> Core_type.pp_var ?preceeding ~attrs:ptp_attributes s ptp_jkind
  ;;
end

and Constructor_decl : sig
  val pp
    :  flatness
    -> Tokens.seq
    -> Longident.str_or_op loc
    -> bound_ty_var list
    -> constructor_arguments
    -> core_type option
    -> attributes
    -> doc option
    -> t
end = struct
  let pp td_flatness tokens name vars args res attrs post_doc =
    let pre_pipe =
      match List.find Tokens.is_token tokens with
      | { desc = Token (BAR, opt); _ } ->
        let pipe, space =
          if not opt
          then S.pipe, nbsp
          else
            let flat = Condition.flat td_flatness in
            S.optional_pipe flat, vanishing_whitespace flat nbsp
        in
        Some (Preceeding.mk pipe space ~indent:2)
      | _ -> None
    in
    let vars =
      match vars with
      | [] -> empty
      | _ -> Core_type.pp_poly_bindings vars ^^ S.dot
    in
    let name = group (constr_ident name.txt) in
    let pipe_and_name, pre_nest = Preceeding.group_with pre_pipe name in
    let constr =
      match args, res with
      | Pcstr_tuple [], None -> pipe_and_name
      | args, None ->
        group (pipe_and_name ^/^ pre_nest @@ nest 2 S.of_)
        ^/^ pre_nest
        @@ nest 2
        @@ Constructor_arguments.pp args
      | Pcstr_tuple [], Some ct ->
        group (pipe_and_name ^/^ pre_nest @@ nest 2 S.colon)
        ^?^ pre_nest
        @@ nest 2 (vars ^?^ Core_type.pp ct)
      | args, Some ct ->
        group (pipe_and_name ^/^ pre_nest @@ nest 2 S.colon)
        ^?^ pre_nest
        @@ nest
             2
             (vars
              ^?^ Constructor_arguments.pp args
              ^/^ S.rarrow
              ^/^ Core_type.pp ct)
    in
    Attribute.attach ~extra_nest:pre_nest ~attrs (group constr)
    |> Doc.attach ~possibly_ambiguous:false ?post_doc
    |> group
  ;;
end

and Type_declaration : sig
  val pp_constraints : ptype_constraint list -> t
  val pp_list : ?subst:bool -> Asttypes.rec_flag -> type_declaration list -> t
end = struct
  let constructor_declaration
    td_flatness
    { pcd_name
    ; pcd_vars
    ; pcd_args
    ; pcd_res
    ; pcd_attributes
    ; pcd_doc
    ; pcd_loc = _
    ; pcd_tokens
    }
    =
    Constructor_decl.pp
      td_flatness
      pcd_tokens
      pcd_name
      pcd_vars
      pcd_args
      pcd_res
      pcd_attributes
      pcd_doc
  ;;

  let pp_variant td_flatness = function
    | [] -> S.pipe
    | cd :: cds ->
      let cd = constructor_declaration td_flatness cd in
      match cds with
      | [] -> cd
      | _ ->
        List.fold_left
          (fun doc cd ->
            doc ^^ softest_line ^^ constructor_declaration td_flatness cd)
          cd
          cds
  ;;

  let type_kind td_flatness = function
    | Ptype_abstract -> empty
    | Ptype_variant cds -> pp_variant td_flatness cds
    | Ptype_record lbls -> Record.pp_decl lbls
    | Ptype_record_unboxed_product lbls -> Record.pp_decl ~unboxed:true lbls
    | Ptype_open -> S.dotdot
  ;;

  let pp_constraints =
    separate_map (break 1) (fun (ct1, ct2, _) ->
      S.constraint_ ^/^ Core_type.pp ct1 ^/^ S.equals ^/^ Core_type.pp ct2)
  ;;

  let rhs_parts ?(subst = false) td_flatness td =
    let eq = if subst then S.colon_equals else S.equals in
    match td.ptype_manifest, td.ptype_kind with
    | None, Ptype_abstract -> []
    | Some ct, Ptype_abstract ->
      [ eq; private_ td.ptype_private ^?^ Core_type.pp_for_decl ct ]
    | Some ct, kind ->
      [ eq
      ; Core_type.pp_for_decl ct
      ; S.equals
      ; private_ td.ptype_private ^?^ type_kind td_flatness kind
      ]
    | None, kind ->
      [ eq; private_ td.ptype_private; type_kind td_flatness kind ]
  ;;

  let pp ~start ?subst td =
    let flatness = flatness_tracker () in
    let kws =
      match start with
      | [] -> assert false
      | first_kw :: other_kws ->
        Ext_attribute.decorate first_kw td.ptype_ext_attrs
        ^?^ separate (break 1) other_kws
    in
    let tconstr =
      Type_constructor.pp_decl
        td.ptype_tokens
        td.ptype_params
        (string td.ptype_name.txt)
    in
    let jkind_parts =
      match td.ptype_jkind_annotation with
      | None -> []
      | Some j -> [ S.colon; Jkind_annotation.pp j ]
    in
    let without_constraint =
      flow
        (break 1)
        (group kws
         :: List.map
              (nest 2)
              (tconstr :: jkind_parts @ rhs_parts ?subst flatness td))
    in
    prefix (group ~flatness without_constraint) (pp_constraints td.ptype_cstrs)
    |> Attribute.attach ~item:true ~attrs:td.ptype_attributes
    |> Doc.attach
         ~text:td.ptype_pre_text
         ?pre_doc:td.ptype_pre_doc
         ?post_doc:td.ptype_post_doc
  ;;

  let rec pp_list ?subst start = function
    | [] -> empty
    | td :: tds -> group (pp ?subst ~start td) ^?^ pp_list ?subst [ S.and_ ] tds
  ;;

  let pp_list ?subst rf tds = pp_list ?subst [ S.type_; nonrec_ rf ] tds
end

and Type_extension : sig
  val pp : type_extension -> t
end = struct
  let pp
    { ptyext_path
    ; ptyext_params
    ; ptyext_constructors
    ; ptyext_private
    ; ptyext_attributes
    ; ptyext_ext_attrs
    ; ptyext_pre_doc
    ; ptyext_post_doc
    ; ptyext_loc = _
    ; ptyext_tokens
    }
    =
    let flatness = flatness_tracker () in
    let kw = Ext_attribute.decorate S.type_ ptyext_ext_attrs in
    let tconstr =
      Type_constructor.pp_decl
        ptyext_tokens
        ptyext_params
        (longident ptyext_path.txt)
    in
    let cstrs =
      separate_map
        (break 1)
        (Extension_constructor.pp flatness)
        ptyext_constructors
    in
    flow
      (break 1)
      (kw
       :: List.map
            (nest 2)
            [ tconstr; S.plus_equals; private_ ptyext_private; cstrs ])
    |> group ~flatness
    |> Attribute.attach ~item:true ~attrs:ptyext_attributes
    |> Doc.attach ?pre_doc:ptyext_pre_doc ?post_doc:ptyext_post_doc
  ;;
end

and Extension_constructor : sig
  val pp : flatness -> extension_constructor -> t
end = struct
  let pp
    te_flatness
    { pext_name
    ; pext_kind
    ; pext_attributes
    ; pext_doc
    ; pext_loc = _
    ; pext_tokens
    }
    =
    match pext_kind with
    | Pext_decl (vars, args, res) ->
      Constructor_decl.pp
        te_flatness
        pext_tokens
        pext_name
        vars
        args
        res
        pext_attributes
        pext_doc
    | Pext_rebind lid ->
      (if starts_with_pipe pext_tokens then S.pipe else empty)
      ^?^ constr_ident pext_name.txt
      ^/^ S.equals
      ^/^ constr_longident lid.txt
      |> Attribute.attach ~attrs:pext_attributes
      |> Doc.attach ?post_doc:pext_doc
  ;;
end

and Type_exception : sig
  val pp : type_exception -> t
end = struct
  let pp
    { ptyexn_constructor
    ; ptyexn_attributes
    ; ptyexn_ext_attrs
    ; ptyexn_pre_doc
    ; ptyexn_post_doc
    ; ptyexn_loc = _
    ; ptyexn_tokens = _
    }
    =
    let extra_nest = nest 2 in
    let pretend_flat = flatness_tracker () in
    group
      (Ext_attribute.decorate S.exception_ ptyexn_ext_attrs
       ^/^ nest 2 (Extension_constructor.pp pretend_flat ptyexn_constructor))
    |> Attribute.attach ~extra_nest ~item:true ~attrs:ptyexn_attributes
    |> Doc.attach ?pre_doc:ptyexn_pre_doc ?post_doc:ptyexn_post_doc
  ;;
end

(** {1 Class language} *)
(** {2 Type expressions for the class language} *)


and Class_type : sig
  val pp : class_type -> t
end = struct
  let rec collect_arrow_args rev_args = function
    | { pcty_desc = Pcty_arrow (arg, res); _ } ->
      collect_arrow_args (arg :: rev_args) res
    | otherwise -> List.rev rev_args, otherwise
  ;;

  let rec pp_desc ct =
    match ct.pcty_desc with
    | Pcty_constr (args, lid) -> Type_constructor.pp_class_constr args lid.txt
    | Pcty_signature (attrs, cs) -> pp_signature attrs cs
    | Pcty_arrow (arrow_arg, rhs) ->
      let args, rhs = collect_arrow_args [ arrow_arg ] rhs in
      Core_type.Arrow.pp
        (flatness_tracker () (* never flat? *))
        []
        args
        ~pp_rhs:(fun ?preceeding () ->
          (* FIXME! *)
          Preceeding.group_with preceeding (pp rhs) |> fst)
    | Pcty_extension ext -> Extension.pp ext
    | Pcty_open (od, ct) ->
      S.let_ ^/^ Open_description.pp od ^/^ S.in_ ^/^ pp ct

  and pp_signature attrs { pcsig_self; pcsig_fields } =
    let obj_with_self =
      Attribute.attach ~attrs S.object_
      ^^
      match pcsig_self with
      | None -> empty
      | Some pcsig_self -> parens (Core_type.pp pcsig_self)
    in
    (* [soft_break]: docstrings can end with a [softline], which must then be
       followed by a blank line, so that they don't attach to the next field. *)
    prefix obj_with_self (separate_map (soft_break 1) pp_field pcsig_fields)
    ^/^ S.end_

  and pp_field
    { pctf_pre_doc
    ; pctf_desc
    ; pctf_attributes
    ; pctf_post_doc
    ; pctf_loc = _
    ; pctf_tokens = _
    }
    =
    group (pp_field_desc pctf_desc)
    |> Attribute.attach ~item:true ~attrs:pctf_attributes
    |> Doc.attach ?pre_doc:pctf_pre_doc ?post_doc:pctf_post_doc

  and pp_field_desc = function
    | Pctf_inherit (attrs, ct) ->
      Attribute.attach ~attrs S.inherit_ ^/^ nest 2 (pp ct)
    | Pctf_val (attrs, (lbl, mut, virt, ct)) ->
      (* As for [val]: [val x :] stays on one line, and the type goes on the
         next if it doesn't fit. *)
      group
        (group
           (Attribute.attach ~attrs S.val_
            ^/^ mutable_ mut
            ^?^ virtual_ virt
            ^?^ nest 2 (string lbl.txt ^/^ S.colon))
         ^/^ nest 2 (Core_type.pp ct))
    | Pctf_method (attrs, (lbl, priv, virt, ct)) ->
      group
        (group
           (Attribute.attach ~attrs S.method_
            ^/^ private_ priv
            ^?^ virtual_ virt
            ^?^ nest 2 (string lbl.txt ^/^ S.colon))
         ^/^ nest 2 (Core_type.pp ct))
    | Pctf_constraint (attrs, (ct1, ct2)) ->
      Attribute.attach ~attrs S.constraint_
      ^/^ nest 2 (Core_type.pp ct1 ^/^ S.equals ^/^ Core_type.pp ct2)
    | Pctf_attribute attr -> Attribute.pp_floating attr
    | Pctf_extension ext -> Extension.pp ~floating:true ext
    | Pctf_docstring s -> Doc.pp_floating s

  and pp
    ({ pcty_desc = _; pcty_attributes; pcty_loc = _; pcty_tokens = _ } as ct)
    =
    pp_desc ct |> Attribute.attach ~attrs:pcty_attributes
  ;;
end

and Class_infos : sig
  val pp_list
    :  'a
    .  ('a -> Layout_module_binding.rhs)
    -> keywords:t list
    -> 'a class_infos list
    -> t
end = struct
  let pp
    pp_expr
    ~keywords
    { pci_ext_attrs
    ; pci_virt
    ; pci_params
    ; pci_name
    ; pci_expr
    ; pci_attributes
    ; pci_value_params
    ; pci_constraint
    ; pci_loc = _
    ; pci_tokens = _
    ; pci_pre_text
    ; pci_pre_doc
    ; pci_post_doc
    }
    =
    let keywords =
      match keywords with
      | [ class_ ] -> Ext_attribute.decorate class_ pci_ext_attrs
      | [ class_; type_ ] ->
        class_ ^/^ Ext_attribute.decorate type_ pci_ext_attrs
      | _ -> assert false
    in
    let value_params = List.map (Argument.pp Pattern.pp) pci_value_params in
    let bound_class_thingy =
      Type_constructor.pp_class_info_decl pci_params pci_name.txt
    in
    let open Layout_module_binding in
    let mk_constraint ct =
      Single_part { equal_or_colon = S.colon; body = Class_type.pp ct }
    in
    pp
      ~pre_text:pci_pre_text
      ?pre_doc:pci_pre_doc
      ~keyword:(keywords ^?^ virtual_ pci_virt)
      bound_class_thingy
      ~params:value_params
      ?constraint_:(Option.map mk_constraint pci_constraint)
      ~rhs:(pp_expr pci_expr)
      ~attrs:pci_attributes
      ~item:true (* [@@] expected for attributes, as for struct/sig items *)
      ?post_doc:pci_post_doc
  ;;

  let rec pp_list pp_expr ~keywords = function
    | [] -> empty
    | x :: xs ->
      pp pp_expr ~keywords x ^?^ pp_list pp_expr ~keywords:[ S.and_ ] xs
  ;;
end

and Class_description : sig
  val pp_list : class_description list -> t
end = struct
  let pp_ct ct =
    Layout_module_binding.Single_part
      { equal_or_colon = S.colon; body = Class_type.pp ct }
  ;;

  let pp_list = Class_infos.pp_list pp_ct ~keywords:[ S.class_ ]
end

and Class_type_declaration : sig
  val pp_list : class_type_declaration list -> t
end = struct
  let pp_ct ct =
    Layout_module_binding.Single_part
      { equal_or_colon = S.equals; body = Class_type.pp ct }
  ;;

  let pp_list = Class_infos.pp_list pp_ct ~keywords:[ S.class_; S.type_ ]
end

(** {2 Value expressions for the class language} *)


and Class_expr : sig
  val pp : class_expr -> t

  val pp_structure
    :  ?preceeding:Preceeding.t
    -> ext_attribute
    -> class_structure
    -> t
end = struct
  let rec pp_desc ext_attr d =
    let ( !! ) kw = Ext_attribute.decorate kw ext_attr in
    match d with
    | Pcl_constr (args, lid) -> Type_constructor.pp_class_constr args lid.txt
    | Pcl_structure cs -> pp_structure ext_attr cs
    | Pcl_fun (params, rhs) ->
      let params = flow_map (break 1) (Argument.pp Pattern.pp) params in
      prefix (prefix !!S.fun_ (group (params ^/^ S.rarrow))) (pp rhs)
    | Pcl_apply (ce, args) -> Application.pp (pp ce) args
    | Pcl_let (rf, vbs, body) ->
      (* FIXME: factorize with Pexp_let *)
      Value_binding.pp_list
        ~item:true
        ~add_in:true
        vbs
        ~start:
          (S.let_
           :: match rf with
              | Nonrecursive -> []
              | Recursive -> [ S.rec_ ])
      ^/^ pp body
    | Pcl_constraint (ce, ct) -> parens (pp ce ^/^ S.colon ^/^ Class_type.pp ct)
    | Pcl_extension ext -> Extension.pp ext
    | Pcl_open (od, ce) ->
      (* FIXME: factorize *)
      S.let_ ^/^ Open_description.pp od ^/^ S.in_ ^/^ pp ce
    | Pcl_parens ce -> parens (pp ce)

  and pp_structure ?preceeding ext_attr { pcstr_self; pcstr_fields } =
    let pre_obj, pre_nest =
      Ext_attribute.decorate S.object_ ext_attr
      |> Preceeding.group_with preceeding
    in
    let obj_with_self =
      pre_obj
      ^^ pre_nest
      @@
      match pcstr_self.ppat_desc with
      | Ppat_any -> empty
      | _ -> Pattern.pp pcstr_self
    in
    prefix
      obj_with_self
      (pre_nest @@ separate_map (softline ^^ softline) pp_field pcstr_fields)
    ^/^ pre_nest S.end_

  and pp_field
    { pcf_pre_doc
    ; pcf_desc
    ; pcf_attributes
    ; pcf_post_doc
    ; pcf_loc = _
    ; pcf_tokens = _
    }
    =
    group (pp_field_desc pcf_desc)
    |> Attribute.attach ~item:true ~attrs:pcf_attributes
    |> Doc.attach ?pre_doc:pcf_pre_doc ?post_doc:pcf_post_doc

  and pp_field_desc = function
    | Pcf_inherit (override, attrs, ce, alias) ->
      let inherit_ = S.inherit_ ^^ override_ override in
      Attribute.attach ~attrs inherit_
      ^/^ nest
            2
            (pp ce
             ^^
             match alias with
             | None -> empty
             | Some s -> break 1 ^^ S.as_ ^/^ string s.txt)
    | Pcf_val (attrs, (lbl, mut, kind)) -> pp_value ~attrs lbl mut kind
    | Pcf_method (attrs, (lbl, priv, kind)) -> pp_method ~attrs lbl priv kind
    | Pcf_constraint (attrs, (ct1, ct2)) ->
      Attribute.attach ~attrs S.constraint_
      ^/^ nest 2 (Core_type.pp ct1 ^/^ S.equals ^/^ Core_type.pp ct2)
    | Pcf_initializer (attrs, e) ->
      Attribute.attach ~attrs S.initializer_ ^/^ nest 2 (Expression.pp e)
    | Pcf_attribute attr -> Attribute.pp_floating attr
    | Pcf_extension ext -> Extension.pp ~floating:true ext
    | Pcf_docstring s -> Doc.pp_floating s

  and pp_value ~attrs lbl mut = function
    | Cfk_virtual ct ->
      Attribute.attach ~attrs S.val_
      ^/^ mutable_ mut
      ^?^ S.virtual_
      ^/^ nest 2 (string lbl.txt ^/^ S.colon ^/^ Core_type.pp ct)
    | Cfk_concrete (over, vb) ->
      let start =
        [ Attribute.attach ~attrs (S.val_ ^^ override_ over); mutable_ mut ]
      in
      Value_binding.pp ~start vb ~add_in:false

  and pp_method ~attrs lbl priv = function
    | Cfk_virtual ct ->
      Attribute.attach ~attrs S.method_
      ^/^ private_ priv
      ^?^ S.virtual_
      ^/^ nest 2 (string lbl.txt ^/^ S.colon ^/^ Core_type.pp ct)
    | Cfk_concrete (over, vb) ->
      let start =
        [ Attribute.attach ~attrs (S.method_ ^^ override_ over); private_ priv ]
      in
      Value_binding.pp ~start vb ~add_in:false

  and pp
    { pcl_ext_attrs; pcl_desc; pcl_attributes; pcl_loc = _; pcl_tokens = _ }
    =
    pp_desc pcl_ext_attrs pcl_desc |> Attribute.attach ~attrs:pcl_attributes
  ;;
end

and Class_declaration : sig
  val pp_list : class_declaration list -> t
end = struct
  let pp_ce ce =
    Layout_module_binding.Single_part
      { equal_or_colon = S.equals; body = Class_expr.pp ce }
  ;;

  let pp_list = Class_infos.pp_list pp_ce ~keywords:[ S.class_ ]
end

(** {1 Module language} *)
(** {2 Type expressions for the module language} *)


and Module_type : sig
  val pp : ?preceeding:Preceeding.t -> module_type -> t

  val as_rhs
    :  ?punct:[ `Separate of t | `Attached of Preceeding.t ]
    -> module_type
    -> Layout_module_binding.rhs
end = struct
  let rec pp_desc ?preceeding = function
    | Pmty_ident lid ->
      Preceeding.group_with preceeding (longident lid.txt) |> fst
    | Pmty_signature (attrs, sg) -> Signature.pp ?preceeding ~attrs sg
    | Pmty_functor (attrs, fps, mty, modes) ->
      let functor_, pre_nest =
        Preceeding.group_with preceeding (Attribute.attach ~attrs S.functor_)
      in
      functor_
      ^/^ pre_nest
            (separate_map (break 1) Functor_parameter.pp fps
             ^/^ S.rarrow
             ^/^ with_modes ~modes (pp mty))
    | Pmty_functor_type (fps, mty, modes) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      let fps =
        List.mapi
          (fun i fp ->
            if i = 0
            then Functor_parameter.pp_type ?preceeding fp
            else pre_nest (Functor_parameter.pp_type fp))
          fps
      in
      separate (break 1) fps
      ^/^ pre_nest (S.rarrow ^/^ with_modes ~modes (pp mty))
    | Pmty_with (mty, cstrs) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      (* [S with type a = b with type c = d and type e = f] is a [Pmty_with]
         inside another: we lay out all the constraints together, so that if any
         goes on its own line, they all do. *)
      let rec collect mty cstrs =
        match mty with
        | { pmty_desc = Pmty_with (inner, inner_cstrs)
          ; pmty_attributes = No_attributes
          ; _
          } -> collect inner (inner_cstrs :: cstrs)
        | _ -> mty, cstrs
      in
      let mty, cstr_groups = collect mty [ cstrs ] in
      let flatness = flatness_tracker () in
      let vspace = vanishing_whitespace (Condition.flat flatness) nbsp in
      let cstrs =
        List.fold_left
          (fun acc cstrs ->
            let _last_and, acc =
              List.fold_left
                (fun (kw, acc) cstr ->
                  let cstr = With_constraint.pp cstr in
                  vspace ^^ S.and_, acc ^?^ group (kw ^^ nbsp ^^ cstr))
                (S.with_, acc)
                cstrs
            in
            acc)
          empty
          cstr_groups
      in
      group ~flatness (pp ?preceeding mty ^?^ pre_nest cstrs)
    | Pmty_typeof (attrs, me) ->
      let kws = S.module_ ^/^ S.type_ ^/^ S.of_ in
      let kws, pre_nest =
        Preceeding.group_with preceeding (Attribute.attach (group kws) ~attrs)
      in
      kws ^/^ pre_nest (Module_expr.pp me)
    | Pmty_extension ext -> Extension.pp ?preceeding ext
    | Pmty_alias lid ->
      Preceeding.group_with preceeding (longident lid.txt) |> fst
    | Pmty_strengthen (mty, lid) ->
      let pre_nest = Preceeding.implied_nest preceeding in
      pp ?preceeding mty ^/^ pre_nest (S.with_ ^/^ longident lid.txt)
    | Pmty_parens mty ->
      let lparen, pre_nest = Preceeding.(preceeding + tight S.lparen) in
      group (pp ~preceeding:lparen mty ^^ pre_nest (hugging ~indent:1 S.rparen))

  and pp
    ?preceeding
    { pmty_desc; pmty_attributes; pmty_loc = _; pmty_tokens = _ }
    =
    pp_desc ?preceeding pmty_desc |> Attribute.attach ~attrs:pmty_attributes
  ;;

  let as_rhs
    ?punct
    ({ pmty_desc; pmty_attributes; pmty_loc = _; pmty_tokens = _ } as mty)
    : Layout_module_binding.rhs
    =
    let equal_or_colon, preceeding =
      match punct with
      | None -> empty, None
      | Some (`Separate p) -> p, None
      | Some (`Attached pre) -> empty, Some pre
    in
    match pmty_desc with
    | Pmty_signature (attrs, sg) ->
      let start, main, stop = Signature.pp_parts ~attrs sg in
      let start, pre_nest = Preceeding.group_with preceeding start in
      let stop = Attribute.attach stop ~attrs:pmty_attributes in
      Three_parts { equal_or_colon; start; main = pre_nest main; stop }
    | Pmty_typeof (attrs, me) ->
      let kws = S.module_ ^/^ S.type_ ^/^ S.of_ in
      let prefix, pre_nest =
        Preceeding.group_with preceeding (Attribute.attach ~attrs (group kws))
      in
      (match Module_expr.as_rhs me with
       | Single_part t ->
         Single_part
           { equal_or_colon; body = prefix ^/^ pre_nest (nest 2 t.body) }
       | Three_parts rhs ->
         Three_parts
           { rhs with
             equal_or_colon
           ; start = prefix ^/^ rhs.start
           ; main = pre_nest rhs.main
           })
    | _ -> Single_part { equal_or_colon; body = pp ?preceeding mty }
  ;;
end

and Functor_parameter : sig
  val pp : ?preceeding:Preceeding.t -> functor_parameter -> t
  val pp_type : ?preceeding:Preceeding.t -> functor_parameter -> t
end = struct
  let pp_named ~preceeding name mty =
    let name, pre_nest = Preceeding.group_with (Some preceeding) name in
    let doc =
      let colon_pre = Preceeding.spaced ~indent:2 S.colon in
      match Module_type.as_rhs ~punct:(`Attached colon_pre) mty with
      | Single_part { equal_or_colon = _; body } ->
        group (name ^/^ pre_nest body)
      | Three_parts { equal_or_colon = _; start; main; stop } ->
        group (group (name ^/^ pre_nest start) ^/^ pre_nest (main ^/^ stop))
    in
    doc, pre_nest
  ;;

  let pp_inside_parens ~preceeding { pfp_desc; pfp_loc = _; pfp_tokens = _ } =
    match pfp_desc with
    | Unit -> Preceeding.group_with (Some preceeding) empty |> fst
    | Named (lbl, mty, modes) ->
      let name =
        match lbl.txt with
        | None -> S.underscore
        | Some s -> string s
      in
      let named, pre_nest = pp_named ~preceeding name mty in
      with_modes named ~modes ~extra_nest:pre_nest
    | Unnamed _ -> assert false
  ;;

  let pp ?preceeding fp =
    let lparen, pre_nest = Preceeding.(preceeding + tight S.lparen) in
    group
      (pp_inside_parens ~preceeding:lparen fp
       ^^ pre_nest (hugging ~indent:1 S.rparen))
  ;;

  let pp_type ?preceeding = function
    | { pfp_desc = Unnamed (mty, modes); _ } ->
      let pre_nest = Preceeding.implied_nest preceeding in
      with_modes (Module_type.pp ?preceeding mty) ~modes ~extra_nest:pre_nest
    | fp -> pp ?preceeding fp
  ;;
end

and Signature : sig
  val pp : ?preceeding:Preceeding.t -> ?attrs:attributes -> signature -> t
  val pp_parts : ?attrs:attributes -> signature -> t * t * t
  val pp_interface : signature -> t
end = struct
  let pp_item_desc = function
    | Psig_value vd -> Value_description.pp vd
    | Psig_type (rf, tds) -> Type_declaration.pp_list rf tds
    | Psig_typesubst tds -> Type_declaration.pp_list ~subst:true Recursive tds
    | Psig_typext te -> Type_extension.pp te
    | Psig_exception exn -> Type_exception.pp exn
    | Psig_module md -> Module_declaration.pp md
    | Psig_modsubst ms -> Module_substitution.pp ms
    | Psig_recmodule mds -> Module_declaration.pp_recmods mds
    | Psig_modtype mty -> Module_type_declaration.pp mty
    | Psig_modtypesubst mty -> Module_type_declaration.pp ~subst:true mty
    | Psig_open od -> Open_description.pp od
    | Psig_include (incl, modalities) ->
      with_modalities ~modalities (Include_description.pp incl) |> group
    | Psig_class cds -> Class_description.pp_list cds
    | Psig_class_type ctds -> Class_type_declaration.pp_list ctds
    | Psig_attribute attr -> Attribute.pp_floating attr
    | Psig_docstring s -> Doc.pp s
    | Psig_extension te -> Extension.pp_toplevel te
    | Psig_jkind jd -> Jkind_declaration.pp jd
  ;;

  let pp_item _flatness it = pp_item_desc it.psig_desc

  let pp_keeping_semi { psg_modalities; psg_items; psg_tokens; psg_loc = _ } =
    let items_tokens =
      match psg_modalities with
      | No_modalities -> psg_tokens
      | Modalities _ ->
        (* The presence of modalities implies that the first [Child_node] in the
           signature's tokens does not map to a signature item. *)
        let saw_child = ref false in
        Std.List.drop_while
          (fun tok ->
            if !saw_child
            then (* we can stop now. *) false
            else (
              saw_child := Tokens.is_child tok;
              true))
          psg_tokens
    in
    Toplevel_items.Sig.pp_grouped_keeping_semi pp_item (psg_items, items_tokens)
  ;;

  let pp_parts ?(attrs = No_attributes) sg =
    let sig_ = Attribute.attach ~attrs S.sig_ in
    ( group (with_modalities sig_ ~modalities:sg.psg_modalities)
    , (match pp_keeping_semi sg with
       | Empty -> softest_line
       | items -> softest_line ^^ items ^^ Toplevel_items.end_of_body_hint ())
    , S.end_ )
  ;;

  let pp ?preceeding ?attrs sg =
    let sig_with_mods, items, end_ = pp_parts ?attrs sg in
    let sig_with_mods, pre_nest =
      Preceeding.group_with preceeding sig_with_mods
    in
    prefix sig_with_mods (pre_nest items) ^/^ pre_nest end_
  ;;

  let pp_interface sg =
    with_modalities empty ~modalities:sg.psg_modalities ^?^ pp_keeping_semi sg
  ;;
end

and Module_declaration : sig
  val pp : module_declaration -> t
  val pp_recmods : module_declaration list -> t
end = struct
  let equal_sign mty =
    match mty.pmty_desc with
    | Pmty_alias _ -> S.equals
    | _ -> S.colon
  ;;

  let pp
    keywords
    { pmd_name = (name, modalities, _)
    ; pmd_body
    ; pmd_attributes
    ; pmd_ext_attrs
    ; pmd_pre_text
    ; pmd_pre_doc
    ; pmd_post_doc
    ; pmd_loc = _
    ; pmd_tokens = _
    }
    =
    let keywords =
      Ext_attribute.decorate (List.hd keywords) pmd_ext_attrs
      :: List.tl keywords
    in
    let binding =
      let name =
        match name.txt with
        | None -> S.underscore
        | Some s -> string s
      in
      match modalities with
      | No_modalities -> name
      | _ -> parens (with_modalities name ~modalities)
    in
    let params, rhs =
      match pmd_body with
      | With_params (params, mty, modes) ->
        let rhs =
          Module_type.as_rhs ~punct:(`Separate S.colon) mty
          |> Layout_module_binding.map_rhs_end (with_modes ~modes)
        in
        List.map Functor_parameter.pp params, rhs
      | Without_params (mty, modalities) ->
        let rhs =
          Module_type.as_rhs ~punct:(`Separate (equal_sign mty)) mty
          |> Layout_module_binding.map_rhs_end (with_modalities ~modalities)
        in
        [], rhs
    in
    Layout_module_binding.pp
      ~item:true
      ~params_indent:4
      ~pre_text:pmd_pre_text
      ?pre_doc:pmd_pre_doc
      ~keyword:(separate (break 1) keywords)
      binding
      ~params
      ~rhs
      ~attrs:pmd_attributes
      ?post_doc:pmd_post_doc
  ;;

  let pp_recmods = function
    | [] -> empty (* assert false? *)
    | md :: mds ->
      pp [ S.module_; S.rec_ ] md ^?^ separate_map (break 1) (pp [ S.and_ ]) mds
  ;;

  let pp pmd = pp [ S.module_ ] pmd
end

and Module_substitution : sig
  val pp : module_substitution -> t
end = struct
  let pp
    { pms_name
    ; pms_manifest
    ; pms_attributes
    ; pms_ext_attrs
    ; pms_pre_doc
    ; pms_post_doc
    ; pms_loc = _
    ; pms_tokens = _
    }
    =
    let rhs =
      Layout_module_binding.Single_part
        { equal_or_colon = S.colon_equals; body = longident pms_manifest.txt }
    in
    Layout_module_binding.pp
      ~item:true
      ?pre_doc:pms_pre_doc
      ~keyword:(Ext_attribute.decorate S.module_ pms_ext_attrs)
      (string pms_name.txt)
      ~rhs
      ~attrs:pms_attributes
      ?post_doc:pms_post_doc
  ;;
end

and Module_type_declaration : sig
  val pp : ?subst:bool -> module_type_declaration -> t
end = struct
  let pp
    ?(subst = false)
    { pmtd_name
    ; pmtd_type
    ; pmtd_attributes
    ; pmtd_ext_attrs
    ; pmtd_pre_doc
    ; pmtd_post_doc
    ; pmtd_loc = _
    ; pmtd_tokens = _
    }
    =
    let rhs =
      Option.map
        (fun mty ->
          let punct = if subst then S.colon_equals else S.equals in
          Module_type.as_rhs ~punct:(`Separate punct) mty)
        pmtd_type
    in
    Layout_module_binding.pp
      ~item:true
      ?pre_doc:pmtd_pre_doc
      ~keyword:(S.module_ ^/^ Ext_attribute.decorate S.type_ pmtd_ext_attrs)
      (string pmtd_name.txt)
      ?rhs
      ~attrs:pmtd_attributes
      ?post_doc:pmtd_post_doc
  ;;
end

and Open_infos : sig
  val pp
    :  'a
    .  ?item:bool
    -> ?preceeding:Preceeding.t
    -> ('a -> Layout_module_binding.rhs)
    -> 'a open_infos
    -> t
end = struct
  let pp
    ?(item = true)
    ?preceeding
    pp_expr
    { popen_expr
    ; popen_override
    ; popen_attributes
    ; popen_ext_attrs
    ; popen_pre_doc
    ; popen_post_doc
    ; popen_loc = _
    ; popen_tokens = _
    }
    =
    let open_kw =
      Ext_attribute.decorate_optional_override
        S.open_
        popen_override
        popen_ext_attrs
    in
    let keywords, pre_nest =
      (if not item then group (S.let_ ^/^ open_kw) else open_kw)
      |> Preceeding.group_with preceeding
    in
    let open_ =
      match pp_expr popen_expr with
      | Layout_module_binding.Single_part doc ->
        group (keywords ^/^ pre_nest @@ nest 2 doc.body)
      | Three_parts { start; main; stop; _ } ->
        group (keywords ^/^ pre_nest start) ^/^ pre_nest (nest 2 main ^/^ stop)
    in
    let extra_nest = pre_nest in
    Attribute.attach ~extra_nest ~item ~attrs:popen_attributes open_
    |> Doc.attach ~extra_nest ?pre_doc:popen_pre_doc ?post_doc:popen_post_doc
  ;;
end

and Open_description : sig
  val pp : open_description -> t
end = struct
  let pp =
    Open_infos.pp (fun lid ->
      Single_part { equal_or_colon = empty; body = longident lid.txt })
  ;;
end

and Open_declaration : sig
  val pp : ?item:bool -> ?preceeding:Preceeding.t -> open_declaration -> t
end = struct
  let pp ?item ?preceeding = Open_infos.pp ?item ?preceeding Module_expr.as_rhs
end

and Include_infos : sig
  val pp : 'a. ('a -> Layout_module_binding.rhs) -> 'a include_infos -> t
end = struct
  let pp
    pp_mod
    { pincl_kind
    ; pincl_mod
    ; pincl_attributes
    ; pincl_ext_attrs
    ; pincl_pre_doc
    ; pincl_post_doc
    ; pincl_loc = _
    ; pincl_tokens = _
    }
    =
    let keywords =
      group
        (Ext_attribute.decorate S.include_ pincl_ext_attrs
         ^?^
         match pincl_kind with
         | Functor -> S.functor_
         | Structure -> empty)
    in
    let include_ =
      match pp_mod pincl_mod with
      | Layout_module_binding.Single_part doc ->
        group (keywords ^/^ nest 2 doc.body)
      | Three_parts { start; main; stop; _ } ->
        group (keywords ^/^ start) ^/^ nest 2 main ^/^ stop
    in
    Attribute.attach ~item:true ~attrs:pincl_attributes include_
    |> Doc.attach ?pre_doc:pincl_pre_doc ?post_doc:pincl_post_doc
  ;;
end

and Include_description : sig
  val pp : include_description -> t
end = struct
  let pp = Include_infos.pp Module_type.as_rhs
end

and Include_declaration : sig
  val pp : include_declaration -> t
end = struct
  let pp = Include_infos.pp Module_expr.as_rhs
end

and With_constraint : sig
  val pp : with_constraint -> t
end = struct
  (* The left-hand side and [=] or [:=] stay on one line; if the right-hand side
     doesn't fit after them, it goes on the next line, indented. *)
  let layout lhs eq rhs = group (group (lhs ^/^ eq) ^/^ nest 2 rhs)

  let pp wc =
    match wc.wc_desc with
    | Pwith_type (params, lid, priv, ct, cstrs) ->
      layout
        (S.type_
         ^/^ Type_constructor.pp_decl wc.wc_tokens params (longident lid.txt))
        S.equals
        (private_ priv
         ^?^ Core_type.pp ct
         ^?^ Type_declaration.pp_constraints cstrs)
    | Pwith_module (lid1, lid2) ->
      layout (S.module_ ^/^ longident lid1.txt) S.equals (longident lid2.txt)
    | Pwith_modtype (lid, mty) ->
      layout
        (S.module_ ^/^ S.type_ ^/^ longident lid.txt)
        S.equals
        (Module_type.pp mty)
    | Pwith_jkind (lid, jk) ->
      layout (S.kind__ ^/^ longident lid.txt) S.equals (Jkind_annotation.pp jk)
    | Pwith_modtypesubst (lid, mty) ->
      layout
        (S.module_ ^/^ S.type_ ^/^ longident lid.txt)
        S.colon_equals
        (Module_type.pp mty)
    | Pwith_typesubst (params, lid, ct) ->
      layout
        (S.type_
         ^/^ Type_constructor.pp_decl wc.wc_tokens params (longident lid.txt))
        S.colon_equals
        (Core_type.pp ct)
    | Pwith_modsubst (lid1, lid2) ->
      layout
        (S.module_ ^/^ longident lid1.txt)
        S.colon_equals
        (longident lid2.txt)
    | Pwith_jkindsubst (lid, jk) ->
      layout
        (S.kind__ ^/^ longident lid.txt)
        S.colon_equals
        (Jkind_annotation.pp jk)
  ;;
end

(** {2 Value expressions for the module language} *)


and Module_expr : sig
  val pp : module_expr -> t
  val as_rhs : module_expr -> Layout_module_binding.rhs
end = struct
  let rec pp { pmod_desc; pmod_attributes; pmod_loc = _; pmod_tokens = _ } =
    pp_desc pmod_desc |> Attribute.attach ~attrs:pmod_attributes

  and pp_desc = function
    | Pmod_ident lid -> longident lid.txt
    | Pmod_structure (attrs, str) -> Structure.pp ~attrs str
    | Pmod_functor (attrs, fps, me) ->
      Attribute.attach ~attrs S.functor_
      ^/^ separate_map (break 1) Functor_parameter.pp fps
      ^/^ S.rarrow
      ^/^ pp me
    | Pmod_apply (m1, m2) -> pp_apply m1 m2
    | Pmod_apply_unit
        { pmod_desc = Pmod_apply (m1, m2); pmod_attributes = No_attributes; _ }
      when is_struct_arg m2 ->
      (* [F (struct ... end) ()]: one argument per line. *)
      pp_apply ~hug:false m1 m2 ^/^ nest 2 (S.lparen ^^ S.rparen)
    | Pmod_apply_unit me -> pp me ^^ nbsp ^^ S.lparen ^^ S.rparen
    | Pmod_constraint (me, mty_opt, modes) ->
      let me = pp me in
      let with_mty =
        match mty_opt with
        | None -> me
        | Some mty -> me ^^ group (break 1 ^^ S.colon) ^/^ Module_type.pp mty
      in
      parens (with_modes ~modes with_mty)
    | Pmod_unpack (attrs, e, ty1, ty2) ->
      parens
        (Attribute.attach ~attrs S.val_
         ^/^ nest
               2
               (Expression.pp e
                ^?^ optional (fun c -> S.colon ^/^ Module_type.pp c) ty1
                ^?^ optional (fun c -> S.coerce ^/^ Module_type.pp c) ty2))
    | Pmod_extension ext -> Extension.pp ext
    | Pmod_parens me -> parens (pp me)

  and is_struct_arg = function
    | { pmod_attributes = No_attributes
      ; pmod_desc = Pmod_parens { pmod_desc = Pmod_structure _; _ }
      ; _
      } -> true
    | _ -> false

  (* [F (struct ... end)] hugs the [struct], but with several arguments (or with
     [~hug:false]) each argument goes on its own line. *)
  and pp_apply ?(hug = true) m1 m2 =
    let hug =
      hug
      &&
      match m1.pmod_desc with
      | Pmod_apply _ | Pmod_apply_unit _ -> false
      | _ -> true
    in
    let m1 =
      match m1 with
      | { pmod_desc = Pmod_apply (m11, m12)
        ; pmod_attributes = No_attributes
        ; _
        }
        when not hug -> pp_apply ~hug:false m11 m12
      | _ -> pp m1
    in
    match m2 with
    | { pmod_attributes = No_attributes
      ; pmod_desc =
          Pmod_parens
            { pmod_attributes = attrs2
            ; pmod_desc = Pmod_structure (attrs, str)
            ; _
            }
      ; _
      } ->
      if hug
      then (
        let start, main, stop = apply_struct m1 str attrs attrs2 in
        start ^/^ main ^/^ stop)
      else (
        let start, main, stop = Structure.pp_parts attrs str in
        let stop = Attribute.attach stop ~attrs:attrs2 in
        m1 ^/^ nest 2 (S.lparen ^^ start ^^ nest 2 main ^/^ stop ^^ S.rparen))
    | _ -> m1 ^/^ nest 2 (pp m2)

  and apply_struct m1 struct_ struct_attrs m2_attrs =
    let start, main, stop = Structure.pp_parts struct_attrs struct_ in
    let first_line_tracker = flatness_tracker () in
    let first_line_flat = Condition.flat first_line_tracker in
    let extra_nest doc = nest ~vanish:first_line_flat 2 doc in
    let start =
      m1
      ^^ group
           ~flatness:first_line_tracker
           (break 1 ^^ extra_nest (S.lparen ^^ start))
    in
    let main = nest 2 main in
    let stop =
      let internal_stop = Attribute.attach stop ~attrs:m2_attrs in
      internal_stop ^^ hugging S.rparen
    in
    start, extra_nest main, extra_nest stop
  ;;

  let as_rhs
    ({ pmod_desc; pmod_attributes; pmod_loc = _; pmod_tokens = _ } as me)
    : Layout_module_binding.rhs
    =
    let equal_or_colon = S.equals in
    match pmod_desc with
    | Pmod_structure (attrs, str) ->
      let start, main, stop = Structure.pp_parts attrs str in
      let stop = Attribute.attach stop ~attrs:pmod_attributes in
      Three_parts { equal_or_colon; start; main; stop }
    (* FIXME: The intent of the following was to have:
       {[
         include
           Foo (struct

           (* items *)
           end)

         module M =
           Foo (struct

           (* items *)
           end)

         module M =
           Foo (struct

           (* items *)
           end)
       ]}
       but that doesn't quite work, the last case is instead:
       {[
         module M =
           Foo (struct

           (* items *)
           end)
       ]} *)
    (*
    | Pmod_apply
        (m1, { pmod_attributes = No_attributes
             ; pmod_desc =
                 Pmod_parens
                   { pmod_attributes = attrs2
                   ; pmod_desc = Pmod_structure (attrs, str)
                   ; _ }
             ; _ }) ->
      let start, main, stop = apply_struct (pp m1) str attrs attrs2 in
      Three_parts { equal_or_colon; start; main; stop }
*)
    | _ -> Single_part { equal_or_colon; body = pp me }
  ;;
end

and Structure : sig
  val pp : ?attrs:attributes -> structure -> t
  val pp_parts : attributes -> structure -> t * t * t
  val pp_implementation : structure -> t
end = struct
  let pp_item flatness item =
    match item.pstr_desc with
    | Pstr_eval (e, attrs) ->
      Attribute.attach ~item:true ~attrs (Expression.pp e)
    | Pstr_value (rf, vbs) ->
      (* FIXME: factorize Pexp_let *)
      Value_binding.pp_list
        ?flatness
        ~item:true
        ~add_in:false
        vbs
        ~start:
          (S.let_
           :: match rf with
              | Nonrecursive -> []
              | Recursive -> [ S.rec_ ])
    | Pstr_primitive vd -> Value_description.pp vd
    | Pstr_type (rf, tds) -> Type_declaration.pp_list rf tds
    | Pstr_typext te -> Type_extension.pp te
    | Pstr_exception exn -> Type_exception.pp exn
    | Pstr_module mb -> Module_binding.pp ~item:true ~keywords:[ S.module_ ] mb
    | Pstr_recmodule mbs -> Module_binding.pp_recmods mbs
    | Pstr_modtype mty -> Module_type_declaration.pp mty
    | Pstr_open od -> Open_declaration.pp od
    | Pstr_class cds -> Class_declaration.pp_list cds
    | Pstr_class_type ctds -> Class_type_declaration.pp_list ctds
    | Pstr_include incl -> Include_declaration.pp incl
    | Pstr_attribute a -> Attribute.pp_floating a
    | Pstr_docstring s -> Doc.pp s
    | Pstr_extension te -> Extension.pp_toplevel te |> group
    | Pstr_jkind jd -> Jkind_declaration.pp jd
  ;;

  let pp_keeping_semi = Toplevel_items.Struct.pp_grouped_keeping_semi pp_item

  let pp ?(attrs = No_attributes) str =
    let struct_ = Attribute.attach ~attrs S.struct_ in
    let items =
      match pp_keeping_semi str with
      | Empty -> empty
      | items -> items ^^ Toplevel_items.end_of_body_hint ()
    in
    group (struct_ ^?^ nest 2 items ^?^ S.end_)
  ;;

  let pp_parts attrs str =
    let str_doc =
      match pp_keeping_semi str with
      | Empty -> empty
      | doc -> softest_line ^^ group doc ^^ Toplevel_items.end_of_body_hint ()
    in
    Attribute.attach ~attrs S.struct_, str_doc, S.end_
  ;;

  let pp_implementation str = group (pp_keeping_semi str)
end

and Value_constraint : sig
  val pp : value_constraint -> t
end = struct
  let pp = function
    | Pvc_constraint { locally_abstract_univars = []; typ } ->
      Type_constraint.pp (Pconstraint typ)
    | Pvc_constraint { locally_abstract_univars = vars; typ } ->
      group
        (S.colon
         ^/^ nest
               2
               (group
                  (S.type_ ^/^ separate_map (break 1) Newtype.pp vars ^^ S.dot)))
      ^/^ nest 2 (Core_type.pp typ)
    | Pvc_coercion { ground; coercion } ->
      Type_constraint.pp (Pcoerce (ground, coercion))
  ;;

  let pp x = group (pp x)
end

and Layout_module_binding : sig
  type rhs =
    | Single_part of
        { equal_or_colon : t
        ; body : t
        }
    | Three_parts of
        { equal_or_colon : t
        ; start : t
        ; main : t
        ; stop : t
        }
    (** Meant for [struct/sig .. end]: we try to keep [start] on the same line
        as what preceeds it, [main] is indented, [stop] is not.

        N.B. also used for value bindings in cases such as
        [let f = function ...], there [start = function] and [stop] is empty. *)

  (** either map the sole part, or the stop part *)
  val map_rhs_end : (t -> t) -> rhs -> rhs

  val pp
    :  ?preceeding:Preceeding.t
    -> ?params_indent:int
    -> ?item:bool
    -> ?pre_text:doc list
    -> ?pre_doc:doc
    -> keyword:t
    -> ?params:t list
    -> ?constraint_:rhs
    -> ?rhs:rhs
    -> ?attrs:attributes
    -> ?post_doc:doc
    -> t
    -> t
end = struct
  type rhs =
    | Single_part of
        { equal_or_colon : t
        ; body : t
        }
    | Three_parts of
        { equal_or_colon : t
        ; start : t
        ; main : t
        ; stop : t
        }

  let map_rhs_end f = function
    | Single_part r -> Single_part { r with body = f r.body }
    | Three_parts r -> Three_parts { r with stop = f r.stop }
  ;;

  let pp
    ?preceeding
    ?(params_indent = 2)
    ~keyword
    ~params
    ?constraint_
    ?rhs
    bound
    =
    let keyword, pre_nest = Preceeding.group_with preceeding (group keyword) in
    let bindings =
      let main = group (keyword ^/^ pre_nest @@ nest 2 bound) in
      match params with
      | [] -> main
      | _ ->
        group
          (main
           ^/^ separate_map
                 (break 1)
                 (fun p -> pre_nest @@ nest params_indent p)
                 params)
    in
    let pre_nest_2 x = pre_nest (nest 2 x) in
    (* [header] (e.g. [module M (X : S) =]) followed by [start] (e.g. [struct]).
       If the header fits on one line, [start] follows it on the same line if it
       fits. Otherwise, [start] goes on a line of its own, rather than after the
       last line of the header, as in [end) = struct]. *)
    let header_then_start header start =
      let header_flatness = flatness_tracker () in
      let header_flat = Condition.flat header_flatness in
      group ~flatness:header_flatness header
      ^^ vanishing_whitespace header_flat hardline
      ^^ group
           (vanishing_whitespace (Condition.not_ header_flat) (break 1)
            ^^ pre_nest start)
    in
    (* In the following, we try to keep colons (or sometimes @@) and equals at
       end of line. *)
    match constraint_, rhs with
    | None, None -> (* abstract module types *) bindings
    | None, Some Single_part { equal_or_colon; body }
    | Some Single_part { equal_or_colon; body }, None ->
      (* [module A = B], [module M : S], etc. *)
      group
      @@ flow (break 1) [ bindings; pre_nest_2 equal_or_colon; pre_nest_2 body ]
    | ( Some Single_part { equal_or_colon = colon; body = typ }
      , Some Single_part { equal_or_colon = equal; body = exp } ) ->
      (* [module M : S = N],
         {[
           module M : S with type foo = bar with module M = N = MODULE_EXPR
         ]}
         ,
         {[
           module M : (functor () -> MODULE_TYPE) = functor () -> MODULE_EXPR
         ]} *)
      group
      @@ flow
           (break 1)
           [ bindings
           ; pre_nest_2 colon
           ; pre_nest_2 typ
           ; pre_nest_2 equal
           ; pre_nest_2 exp
           ]
    | None, Some Three_parts { equal_or_colon; start; main; stop }
    | Some Three_parts { equal_or_colon; start; main; stop }, None ->
      (* [module M : sig (* items *) end],
         {[
           module M = struct

           (* items *)
           end
         ]}
         ,
         {[
           module type M = sig

           (* items *)
           end
         ]} *)
      group
        (header_then_start
           (flow (break 1) [ bindings; pre_nest_2 equal_or_colon ])
           start (* don't indent struct/sig if it's on its own line *)
         ^?^ pre_nest_2 main
         ^?^ pre_nest stop)
    | ( Some Three_parts { equal_or_colon = colon; start; main; stop }
      , Some Single_part { equal_or_colon = equal; body } ) ->
      (* {[
           module M : sig

           (* items *)
           end = MODULE_EXPR
         ]}
         ,
         {[
           module M : sig

           (* items *)
           end = MODULE_EXPR
         ]} *)
      group
        (flow
           (break 1)
           [ bindings
           ; pre_nest_2 colon
           ; pre_nest start (* same as case above *)
           ]
         ^?^ pre_nest_2 main
         ^?^ flow (break 1) [ pre_nest stop; pre_nest_2 equal; pre_nest_2 body ])
    | ( Some Single_part { equal_or_colon = colon; body = typ }
      , Some Three_parts { equal_or_colon = equal; start; main; stop } ) ->
      group
        (header_then_start
           (flow
              (break 1)
              [ bindings; pre_nest_2 colon; pre_nest_2 typ; pre_nest_2 equal ])
           start (* same as above *)
         ^?^ pre_nest_2 main
         ^?^ pre_nest stop)
    | Some Three_parts typ, Some Three_parts exp ->
      let with_sig =
        (* Could fit on one line even if the whole binding doesn't *)
        group
          (flow
             (break 1)
             [ bindings
             ; pre_nest_2 typ.equal_or_colon
             ; pre_nest typ.start (* same as above *)
             ]
           ^?^ pre_nest_2 typ.main
           ^?^ pre_nest typ.stop)
      in
      group
        (flow
           (break 1)
           [ with_sig
           ; pre_nest_2 exp.equal_or_colon
           ; pre_nest exp.start (* likewise *)
           ]
         ^?^ pre_nest_2 exp.main
         ^?^ pre_nest exp.stop)
  ;;

  let pp
    ?preceeding
    ?params_indent
    ?item
    ?pre_text
    ?pre_doc
    ~keyword
    ?(params = [])
    ?constraint_
    ?rhs
    ?(attrs = No_attributes)
    ?post_doc
    bound
    =
    (* Here we assume that [preceeding] cannot be [Some _] at the same time as
       [pre_text] or [pre_doc]. *)
    pp ?preceeding ?params_indent ~keyword ~params ?constraint_ ?rhs bound
    |> Attribute.attach ?item ~attrs
    |> Doc.attach ?text:pre_text ?pre_doc ?post_doc
  ;;
end

and Value_binding : sig
  (** [flatness] tracks whether the last binding, without its docstrings, fits
      on one line. *)
  val pp_list
    :  ?preceeding:Preceeding.t
    -> ?flatness:flatness
    -> ?item:bool
    -> add_in:bool
    -> start:t list
    -> value_binding list
    -> t

  val pp
    :  ?preceeding:Preceeding.t
    -> ?flatness:flatness
    -> ?item:bool
    -> add_in:bool
    -> start:t list
    -> value_binding
    -> t
end = struct
  let layout ?preceeding ~keyword ~params ?constraint_ ?rhs bound in_kw =
    let keyword = group keyword in
    let bindings =
      let main = keyword ^^ group (break 1 ^^ nest 2 bound) in
      match params with
      | [] -> main
      | _ -> group (main ^/^ separate_map (break 1) (nest 2) params)
    in
    let binding =
      match constraint_, rhs with
      (* let-punned *)
      | None, None -> group (bindings ^?^ in_kw)
      | Some doc, None -> group (bindings ^/^ (nest 2 doc ^?^ in_kw))
      (* constraint-less *)
      | None, Some Layout_module_binding.Single_part { equal_or_colon; body } ->
        group
          (group (bindings ^/^ nest 2 equal_or_colon) ^/^ nest 2 body ^?^ in_kw)
      | None, Some Three_parts { equal_or_colon = equal; start; main; stop } ->
        let bindings_and_main =
          group (bindings ^/^ nest 2 (group (equal ^/^ start))) ^/^ nest 2 main
        in
        group (group bindings_and_main ^?^ stop ^?^ in_kw)
      (* constraint and body *)
      | Some typ, Some Single_part { equal_or_colon = equal; body = exp } ->
        group
          (group (group (bindings ^/^ nest 2 typ) ^/^ nest 2 equal)
           ^/^ nest 2 exp
           ^?^ in_kw)
      | Some doc, Some Three_parts { equal_or_colon = equal; start; main; stop }
        ->
        let bindings_cstr_main =
          group
            (group (bindings ^/^ nest 2 doc)
             ^/^ nest 2 (group (equal ^/^ start)))
          ^/^ nest 2 main
        in
        group (group bindings_cstr_main ^?^ stop ^?^ in_kw)
    in
    (* What preceeds the binding (and comments after it) is grouped with the
       whole binding, so that it doesn't affect how the binding is laid out. *)
    fst (Preceeding.group_with preceeding binding)
  ;;

  let rhs e =
    let equal_or_colon = S.equals in
    match e.pexp_desc with
    | Pexp_exclave e ->
      (* N.B. if there were attributes we'd see [Pexp_parens] *)
      let kw, exp = Expression.pp_exclave_parts e in
      Layout_module_binding.Three_parts
        { equal_or_colon; start = kw; main = exp; stop = empty }
    | Pexp_function ([], _, body) ->
      (* N.B. if there were attributes we'd see [Pexp_parens] *)
      Function_body.as_rhs body
    | Pexp_function _ ->
      (* Specialized version of [Expression.pp_function]: we don't indent *)
      let (fun_and_params, body) = Expression.pp_function_parts e in
      let fun_ = group (fun_and_params ^/^ body) in
      (* N.B. there can be attributes here in unexpected cases, for instance:
         [fun _ -> x; [@attr]] the semicolon make the attribute attach to the
         function, not the body. *)
      let body = Attribute.attach fun_ ~attrs:e.pexp_attributes in
      Single_part { equal_or_colon; body }
    | _ -> Single_part { equal_or_colon; body = Expression.pp e }
  ;;

  let pp
    ?preceeding
    ?flatness
    ?(item = false)
    ~add_in
    ~start
    { pvb_legacy_modes
    ; pvb_is_poly
    ; pvb_pat
    ; pvb_modes
    ; pvb_params
    ; pvb_constraint
    ; pvb_ret_modes
    ; pvb_expr
    ; pvb_attributes
    ; pvb_pre_text
    ; pvb_pre_doc
    ; pvb_post_doc
    ; pvb_loc = _
    ; pvb_tokens = _
    ; pvb_ext_attrs
    }
    =
    let start =
      match start with
      | [] -> assert false
      | first_kw :: other_kws ->
        let other_kws =
          if pvb_is_poly then other_kws @ [ S.poly__ ] else other_kws
        in
        let decorated =
          Ext_attribute.decorate_value_binding first_kw pvb_ext_attrs
        in
        flow (break 1) (decorated :: List.map (nest 2) other_kws)
    in
    let kw_and_modes = start ^?^ modes_legacy pvb_legacy_modes in
    let pat = Pattern.pp pvb_pat in
    let pat =
      match pvb_modes with
      | No_modes -> pat
      | modes -> parens (with_modes pat ~modes)
    in
    let params = List.map Function_param.pp pvb_params in
    let constraint_ =
      match pvb_constraint, pvb_ret_modes with
      | None, No_modes -> None
      | None, lst -> Some (S.at ^/^ modes lst)
      | Some vc, lst -> Some (with_modes (Value_constraint.pp vc) ~modes:lst)
    in
    let attrs, in_kw =
      if not add_in
      then pvb_attributes, empty
      else
        (* The attrs go before [in]. In this case there are also no docs, so the
           later call to attach is a noop. But I'd rather leave it than have two
           separate code paths depending on whether we're adding [in] or not. *)
        No_attributes, Attribute.pp_list ~item:true pvb_attributes ^?^ S.in_
    in
    layout
      ?preceeding
      ~keyword:kw_and_modes
      pat
      ~params
      ?constraint_
      ?rhs:(Option.map rhs pvb_expr)
      in_kw
    |> Attribute.attach ~item ~attrs
    |> (fun d -> if Option.is_some flatness then group ?flatness d else d)
    |> Doc.attach ~text:pvb_pre_text ?pre_doc:pvb_pre_doc ?post_doc:pvb_post_doc
  ;;

  let pp_ands ?(extra_nest = Fun.id) ?flatness ~add_in ~item ~sep bindings =
    let rec aux = function
      | [] -> assert false
      | [ it ] ->
        extra_nest @@ group (pp ?flatness ~item ~add_in ~start:[ S.and_ ] it)
      | it :: its ->
        extra_nest (group (pp ~item ~add_in:false ~start:[ S.and_ ] it))
        ^^ sep
        ^^ aux its
    in
    aux bindings
  ;;

  let pp_list ?preceeding ?flatness ?(item = false) ~add_in ~start = function
    | [] -> empty
    | [ x ] -> pp ?preceeding ?flatness ~item ~add_in ~start x
    | x :: xs ->
      let sep = if item then softline ^^ softline else softest_line in
      let extra_nest =
        Option.map (fun _ -> Preceeding.implied_nest preceeding) preceeding
      in
      group (pp ?preceeding ~add_in:false ~item ~start x)
      ^^ sep
      ^^ pp_ands ?extra_nest ?flatness ~add_in ~item ~sep xs
  ;;
end

and Module_binding : sig
  val pp
    :  ?item:bool
    -> ?preceeding:Preceeding.t
    -> keywords:t list
    -> module_binding
    -> t

  val pp_recmods : module_binding list -> t
end = struct
  let modal_constraint constr mode_l : Layout_module_binding.rhs option =
    let mty_as_rhs mty = Module_type.as_rhs ~punct:(`Separate S.colon) mty in
    match Option.map mty_as_rhs constr, mode_l with
    | None, No_modes -> None
    | Some rhs, modes ->
      Some (Layout_module_binding.map_rhs_end (with_modes ~modes) rhs)
    | None, at_modes ->
      Some (Single_part { equal_or_colon = S.at; body = modes at_modes })
  ;;

  let pp
    ?item
    ?preceeding
    ~keywords
    { pmb_ext_attrs
    ; pmb_name = (name, name_modes, _)
    ; pmb_params
    ; pmb_constraint
    ; pmb_modes
    ; pmb_expr
    ; pmb_attributes
    ; pmb_pre_text
    ; pmb_pre_doc
    ; pmb_post_doc
    ; pmb_loc = _
    ; pmb_tokens = _
    }
    =
    let kw =
      separate_map
        (break 1)
        (fun kw ->
          if kw = S.module_ || kw = S.and_
          then Ext_attribute.decorate kw pmb_ext_attrs
          else kw)
        keywords
    in
    let bound =
      let name =
        match name.txt with
        | None -> S.underscore
        | Some s -> string s
      in
      match name_modes with
      | No_modes -> name
      | modes -> parens (with_modes name ~modes)
    in
    let params = List.map Functor_parameter.pp pmb_params in
    let constraint_ = modal_constraint pmb_constraint pmb_modes in
    Layout_module_binding.pp
      ?preceeding
      ~pre_text:pmb_pre_text
      ?pre_doc:pmb_pre_doc
      ~keyword:kw
      bound
      ~params_indent:4
      ~params
      ?constraint_
      ~rhs:(Module_expr.as_rhs pmb_expr)
      ~attrs:pmb_attributes
      ?item
      ?post_doc:pmb_post_doc
  ;;

  let rec pp_recmods keywords = function
    | [] -> empty
    | [ mb ] -> pp ~item:true ~keywords mb
    | mb :: mbs ->
      pp ~item:true ~keywords mb
      ^^ softline
      ^^ softline
      ^^ pp_recmods [ S.and_ ] mbs
  ;;

  let pp_recmods = pp_recmods [ S.module_; S.rec_ ]
end

and Jkind_annotation : sig
  val pp : jkind_annotation -> t
end = struct
  let rec pp_desc = function
    | Pjk_default -> S.underscore
    | Pjk_abbreviation lid -> longident lid.txt
    | Pjk_operator (jk, axes) ->
      flow (break 1) (pp jk :: List.map (fun a -> string a.Location.txt) axes)
    | Pjk_mod (jk, ms) -> pp jk ^/^ S.mod_ ^/^ modes ms
    | Pjk_with (jk, ct, modalities) ->
      pp jk
      ^/^ group
            (S.with_ ^/^ nest 2 (Core_type.pp ct |> with_modalities ~modalities))
    | Pjk_kind_of ct -> S.kind_of__ ^/^ Core_type.pp ct
    | Pjk_product jks -> separate_map (break 1 ^^ S.ampersand ^^ break 1) pp jks
    | Pjk_parens jkd -> parens (pp_desc jkd)

  and pp jk = pp_desc jk.pjka_desc

  let pp jk = group (pp jk)
end

and Jkind_declaration : sig
  val pp : jkind_declaration -> t
end = struct
  let pp
    { pjkind_pre_doc
    ; pjkind_ext_attrs
    ; pjkind_name
    ; pjkind_manifest
    ; pjkind_attributes
    ; pjkind_post_doc
    ; pjkind_loc = _
    ; pjkind_tokens = _
    }
    =
    let kw = Ext_attribute.decorate S.kind__ pjkind_ext_attrs in
    Attribute.attach
      ~item:true
      ~attrs:pjkind_attributes
      (kw
       ^/^ string pjkind_name.txt
       ^?^
       match pjkind_manifest with
       | None -> empty
       | Some annot -> S.equals ^/^ Jkind_annotation.pp annot)
    |> group
    |> Doc.attach ?pre_doc:pjkind_pre_doc ?post_doc:pjkind_post_doc
  ;;
end

module Toplevel = struct
  let directive_argument { pdira_desc; pdira_loc = _ } =
    match pdira_desc with
    | Pdir_string (s, None) -> String_lit.pp s
    | Pdir_string (s, Some delim) -> fancy_string "{%s|%s|%s}" delim s delim
    | Pdir_int (nb, None) -> string nb
    | Pdir_int (nb, Some suffix) -> stringf "%s%c" nb suffix
    | Pdir_ident lid -> longident lid
    | Pdir_bool b -> string (Bool.to_string b)
  ;;

  let directive { pdir_name; pdir_arg; pdir_loc = _; pdir_tokens = _ } =
    let name = S.hash ^^ string pdir_name.txt in
    match pdir_arg with
    | None -> name
    | Some arg -> group (name ^/^ nest 2 (directive_argument arg))
  ;;

  (* The [;;] of a toplevel script are never optional, so there is no flatness
     to track. *)
  let pp_phrase _flatness = function
    | Ptop_dir dir -> directive dir
    | Ptop_def str -> Structure.pp_implementation str
  ;;

  let pp_use_file uf =
    group (Toplevel_items.Top.pp_grouped_keeping_semi pp_phrase uf)
  ;;
end
