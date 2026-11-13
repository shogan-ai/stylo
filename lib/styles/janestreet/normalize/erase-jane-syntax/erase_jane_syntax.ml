open Ocaml_syntax
open Parsetree
open Token_helpers

let no_ext_attrs = function
  | { pea_ext = None; pea_attrs = No_attributes } -> true
  | _ -> false
;;

module Implicit_source_pos = struct
  let mk_lexing_lident ~pos lident =
    let mk_ident_tok ?(uppercase = true) s =
      let tok : Parser_tokens.token =
        if uppercase then UIDENT s else LIDENT s
      in
      { Tokens.desc = Token (tok, false); pos }
    in
    let mk_ldot ?uppercase lid s =
      let tokens =
        [ { Tokens.desc = Child_node; pos }
        ; { desc = Token (DOT, false); pos }
        ; mk_ident_tok ?uppercase s
        ]
      in
      { Longident.desc =
          Ldot (Location.mknoloc lid, Location.mknoloc (Longident.Str s))
      ; tokens
      }
    in
    let stdlib =
      let str = "Stdlib" in
      { Longident.desc = Lident (Str str); tokens = [ mk_ident_tok str ] }
    in
    let lexing = mk_ldot stdlib "Lexing" in
    mk_ldot ~uppercase:false lexing lident
  ;;

  let dummy_pos_lid pos = mk_lexing_lident ~pos "dummy_pos"
  let position_lid pos = mk_lexing_lident ~pos "position"

  let is_call_pos : extension -> bool = function
    | { txt = [ "call_pos" ]; _ }, PStr { pst_items = []; _ }, _ -> true
    | _ -> false
  ;;

  let is_src_pos : extension -> bool = function
    | { txt = [ "src_pos" ]; _ }, PStr { pst_items = []; _ }, _ -> true
    | _ -> false
  ;;

  let mk_typ typ =
    match typ.ptyp_desc with
    | Ptyp_extension
        ( { txt = [ "call_pos" ]; _ }
        , PStr { pst_items = []; pst_tokens; _ }
        , ext_tokens ) ->
      let comments =
        List.filter Tokens.is_comment pst_tokens
        @ List.filter Tokens.is_comment ext_tokens
      in
      let pos = typ.ptyp_loc.loc_start in
      let lid = position_lid pos in
      let lid_loc = Location.mkloc lid typ.ptyp_loc in
      let tokens = { Tokens.desc = Child_node; pos } :: comments in
      { typ with ptyp_desc = Ptyp_constr ([], lid_loc); ptyp_tokens = tokens }
    | _ -> assert false
  ;;

  let mk_default ~loc ~attrs pst_tokens ext_tokens =
    let comments =
      List.filter Tokens.is_comment pst_tokens
      @ List.filter Tokens.is_comment ext_tokens
    in
    let pos = loc.Location.loc_start in
    let lid = dummy_pos_lid pos in
    let lid_loc = Location.mkloc lid loc in
    let tokens = { Tokens.desc = Child_node; pos } :: comments in
    { pexp_ext_attr = { pea_ext = None; pea_attrs = No_attributes }
    ; pexp_desc = Pexp_ident lid_loc
    ; pexp_loc = loc
    ; pexp_attributes = attrs
    ; pexp_tokens = tokens
    }
  ;;

  let default_of_exp e =
    match e.pexp_desc with
    | Pexp_extension (_, PStr { pst_tokens; _ }, ext_tokens) ->
      mk_default ~loc:e.pexp_loc ~attrs:e.pexp_attributes pst_tokens ext_tokens
    | _ -> assert false
  ;;

  let default_of_typ typ =
    match typ.ptyp_desc with
    | Ptyp_extension (_, PStr { pst_tokens; _ }, ext_tokens) ->
      mk_default
        ~loc:typ.ptyp_loc
        ~attrs:typ.ptyp_attributes
        pst_tokens
        ext_tokens
    | _ -> assert false
  ;;
end

module Constant = struct
  let rewrite { pconst_desc; pconst_loc; pconst_tokens } =
    match pconst_desc with
    | Pconst_unboxed_float (sign, lit, modifier) ->
      { pconst_desc = Pconst_float (sign, lit, modifier)
      ; pconst_loc
      ; pconst_tokens =
          Tokens.Seq.search_and_replace
            [ HASH_FLOAT (lit, modifier), FLOAT (lit, modifier) ]
            pconst_tokens
      }
    | Pconst_unboxed_integer (sign, lit, modifier) ->
      { pconst_desc = Pconst_integer (sign, lit, Some modifier)
      ; pconst_loc
      ; pconst_tokens =
          Tokens.Seq.search_and_replace
            [ HASH_INT (lit, Some modifier), INT (lit, Some modifier) ]
            pconst_tokens
      }
    | Pconst_untagged_char (ch, src) ->
      { pconst_desc = Pconst_char (ch, src)
      ; pconst_loc
      ; pconst_tokens =
          Tokens.Seq.search_and_replace
            [ HASH_CHAR (ch, src), CHAR (ch, src) ]
            pconst_tokens
      }
    | Pconst_integer _ | Pconst_char _ | Pconst_string _ | Pconst_float _ ->
      { pconst_desc; pconst_loc; pconst_tokens }
  ;;
end

let token_of_legacy_mode (m : mode Location.loc) : Parser_tokens.token =
  match m.txt with
  | Mode "local" -> LOCAL
  | _ -> assert false
;;

let rec expression e =
  let fold_into ~parent parent_kw_tok child =
    assert (no_ext_attrs parent.pexp_ext_attr);
    let parent_tokens, merged_attributes =
      Attributes.merge
        parent.pexp_tokens
        parent.pexp_attributes
        child.pexp_attributes
    in
    let tokens =
      parent_tokens
      |> Tokens.Seq.without ~token:parent_kw_tok
      |> Tokens.replace_first_child ~subst:child.pexp_tokens
    in
    (* explicit recursion: as one level disappeared the visitor which recurses
       on children would skip [child] (as it was bumped up one level, so only
       its children would be visited). *)
    expression
      { child with pexp_tokens = tokens; pexp_attributes = merged_attributes }
  in
  match e.pexp_desc with
  | Pexp_mode_legacy (m, me) -> fold_into ~parent:e (token_of_legacy_mode m) me
  | Pexp_stack se -> fold_into ~parent:e STACK se
  | Pexp_exclave ee -> fold_into ~parent:e EXCLAVE ee
  | Pexp_borrow be -> fold_into ~parent:e BORROW be
  | Pexp_unboxed_unit ->
    let lid_loc, exp_tokens = Unboxed.unit ~loc:e.pexp_loc e.pexp_tokens in
    { e with
      pexp_desc = Pexp_construct (lid_loc, None)
    ; pexp_tokens = exp_tokens
    }
  | Pexp_constant c -> { e with pexp_desc = Pexp_constant (Constant.rewrite c) }
  | Pexp_unboxed_bool b ->
    let lid_loc, exp_tokens = Unboxed.bool ~loc:e.pexp_loc e.pexp_tokens b in
    { e with
      pexp_desc = Pexp_construct (lid_loc, None)
    ; pexp_tokens = exp_tokens
    }
  | Pexp_unboxed_tuple fields ->
    (* For the sake of simplicity: keep it in parens *)
    let inner_tokens, outer_tokens =
      Unboxed.tuple_tokens ~loc:e.pexp_loc e.pexp_tokens
    in
    let inner =
      { pexp_desc = Pexp_tuple fields
      ; pexp_loc = e.pexp_loc
      ; pexp_ext_attr = { pea_ext = None; pea_attrs = No_attributes }
      ; pexp_attributes = No_attributes
      ; pexp_tokens = inner_tokens
      }
    in
    { e with
      pexp_desc = Pexp_parens { exp = inner; optional = false }
    ; pexp_tokens = outer_tokens
    }
  | Pexp_record_unboxed_product (re, fields) ->
    { e with
      pexp_desc = Pexp_record (re, fields)
    ; pexp_tokens =
        Tokens.Seq.search_and_replace [ HASHLBRACE, LBRACE ] e.pexp_tokens
    }
  | Pexp_unboxed_field (re, fn) ->
    { e with
      pexp_desc = Pexp_field (re, fn)
    ; pexp_tokens = Tokens.Seq.search_and_replace [ DOTHASH, DOT ] e.pexp_tokens
    }
  | Pexp_extension ext when Implicit_source_pos.is_src_pos ext ->
    Implicit_source_pos.default_of_exp e
  | Pexp_constraint (ce, None, modes) ->
    { e with
      pexp_desc = Pexp_parens { exp = ce; optional = false }
    ; pexp_tokens =
        Modes_and_modalities.Modes.remove_from_tokens modes e.pexp_tokens
        |> Tokens.Seq.without ~token:COLON
    }
  | Pexp_constraint (ce, ct, modes) ->
    { e with
      pexp_desc = Pexp_constraint (ce, ct, No_modes)
    ; pexp_tokens =
        Modes_and_modalities.Modes.remove_from_tokens modes e.pexp_tokens
    }
  | Pexp_function (params, cstrt, body) ->
    { e with
      pexp_desc =
        Pexp_function
          (params, { cstrt with ret_mode_annotations = No_modes }, body)
    ; pexp_tokens =
        Modes_and_modalities.Modes.remove_from_tokens
          cstrt.ret_mode_annotations
          e.pexp_tokens
    }
  | _ -> e
;;

let pattern p =
  match p.ppat_desc with
  | Ppat_unboxed_unit ->
    let lid_loc, exp_tokens = Unboxed.unit ~loc:p.ppat_loc p.ppat_tokens in
    { p with
      ppat_desc = Ppat_construct (lid_loc, None)
    ; ppat_tokens = exp_tokens
    }
  | Ppat_constant c -> { p with ppat_desc = Ppat_constant (Constant.rewrite c) }
  | Ppat_interval (c1, c2) ->
    { p with
      ppat_desc = Ppat_interval (Constant.rewrite c1, Constant.rewrite c2)
    }
  | Ppat_unboxed_bool b ->
    let lid_loc, pat_tokens = Unboxed.bool ~loc:p.ppat_loc p.ppat_tokens b in
    { p with
      ppat_desc = Ppat_construct (lid_loc, None)
    ; ppat_tokens = pat_tokens
    }
  | Ppat_unboxed_tuple (fields, cf) ->
    (* As in expressions, we keep parentheses *)
    let inner_tokens, outer_tokens =
      Unboxed.tuple_tokens ~loc:p.ppat_loc p.ppat_tokens
    in
    let inner =
      { ppat_desc = Ppat_tuple (fields, cf)
      ; ppat_loc = p.ppat_loc
      ; ppat_ext_attr = { pea_ext = None; pea_attrs = No_attributes }
      ; ppat_attributes = No_attributes
      ; ppat_tokens = inner_tokens
      }
    in
    { p with
      ppat_desc = Ppat_parens { pat = inner; optional = false }
    ; ppat_tokens = outer_tokens
    }
  | Ppat_record_unboxed_product (fields, cf) ->
    { p with
      ppat_desc = Ppat_record (fields, cf)
    ; ppat_tokens =
        Tokens.Seq.search_and_replace [ HASHLBRACE, LBRACE ] p.ppat_tokens
    }
  | Ppat_constraint (subp, tc, modes) ->
    { p with
      ppat_desc = Ppat_constraint (subp, tc, No_modes)
    ; ppat_tokens =
        Modes_and_modalities.Modes.remove_from_tokens modes p.ppat_tokens
    }
  | _ -> p
;;

module Argument = struct
  let erase_modes a =
    let desc, legacy_modes, modes =
      match a.parg_desc with
      | Parg_unlabelled arg ->
        ( Parg_unlabelled { arg with legacy_modes = No_modes; modes = No_modes }
        , arg.legacy_modes
        , arg.modes )
      | Parg_labelled arg ->
        ( Parg_labelled { arg with legacy_modes = No_modes; modes = No_modes }
        , arg.legacy_modes
        , arg.modes )
    in
    let tokens =
      let open Modes_and_modalities in
      Modes.remove_from_tokens legacy_modes a.parg_tokens
      |> Modes.remove_from_tokens modes
    in
    { a with parg_desc = desc; parg_tokens = tokens }
  ;;

  let cleanup_parens a =
    (* TODO: fix or remove (hopefully just remove and rely on a more general
       solution for parens). *)
    a
  ;;
  (* (* FIXME: incorrect when the pattern is non-trivial, e.g. (Some x). *)
     match a.parg_desc with | Parg_unlabelled
     [{ legacy_modes=No_modes; typ_constraint=None; modes=No_modes; _ }] |
     Parg_labelled
     [{ legacy_modes=No_modes; typ_constraint=None; modes=No_modes; default=None; _ }]
     ->
     [{ a with parg_tokens = a.parg_tokens |> Tokens.Seq.without ~token:LPAREN |> Tokens.Seq.without ~token:RPAREN }]
     | _ -> a *)

  let rewrite_call_pos_ext a =
    match a.parg_desc with
    | Parg_labelled
        ({ optional = false
         ; typ_constraint =
             Some Pconstraint ({ ptyp_desc = Ptyp_extension ext; _ } as typ)
         ; maybe_punned = None
         ; _
         } as arg_info)
      when Implicit_source_pos.is_call_pos ext ->
      let default = Implicit_source_pos.default_of_typ typ in
      let parg_desc =
        Parg_labelled
          { arg_info with
            optional = true
          ; typ_constraint = None
          ; default = Some default
          }
      in
      let parg_tokens =
        (* Not strictly necessary, but cleaner. Also might be helpful when
           looking at the rewritten tokens stream during debug sessions. *)
        Tokens.Seq.search_and_replace
          [ TILDE, QUESTION; COLON, EQUAL ]
          a.parg_tokens
      in
      { a with parg_desc; parg_tokens }
    | Parg_labelled
        ({ optional = false
         ; typ_constraint = None
         ; maybe_punned =
             Some
               ({ ppat_desc =
                    Ppat_constraint
                      ( p
                      , Some ({ ptyp_desc = Ptyp_extension ext; _ } as typ)
                      , m )
                ; _
                } as pat)
         ; _
         } as arg_info)
      when Implicit_source_pos.is_call_pos ext ->
      let default = Implicit_source_pos.default_of_typ typ in
      let not_punned, extruded_child_node =
        match Tokens.Seq.split ~on:COLON pat.ppat_tokens with
        | sub_pat_tokens, _colon :: child_node :: following_tokens ->
          ( { pat with
              ppat_desc = Ppat_constraint (p, None, m)
            ; ppat_tokens = sub_pat_tokens @ following_tokens
            }
          , child_node )
        | _ -> assert false
      in
      let parg_desc =
        Parg_labelled
          { arg_info with
            optional = true
          ; maybe_punned = Some not_punned
          ; default = Some default
          }
      in
      let parg_tokens =
        let open Tokens in
        match
          a.parg_tokens
          |> Seq.search_and_replace
               (* Not strictly necessary, but cleaner. Also might be helpful
                  when looking at the rewritten tokens stream during debug
                  sessions. *)
               [ LABEL arg_info.name, OPTLABEL arg_info.name; TILDE, QUESTION ]
          |> Seq.split_on_child ~pos:pat.ppat_loc.loc_start
        with
        | before, pat_child_node :: after ->
          before
          @ { desc = Token (LPAREN, false); pos = pat.ppat_loc.loc_start }
            :: pat_child_node
            :: { desc = Token (EQUAL, false); pos = extruded_child_node.pos }
            :: extruded_child_node
            :: { desc = Token (RPAREN, false); pos = pat.ppat_loc.loc_end }
            :: after
        | _ -> assert false
      in
      { a with parg_desc; parg_tokens }
    | _ -> a
  ;;

  let generic_erase a = erase_modes a |> cleanup_parens

  (* Additionnaly remove [%call_pos] from:
     - Pcl_fun
     - pci_value_params
     - Pparam_val *)
  let erase_function_param a =
    erase_modes a |> rewrite_call_pos_ext |> cleanup_parens
  ;;
end

let value_binding vb =
  let open Modes_and_modalities in
  let tokens_without_pat_modes =
    match vb.pvb_modes with
    | No_modes -> vb.pvb_tokens
    | Modes _ as m ->
      Modes.remove_from_tokens m vb.pvb_tokens
      |> Tokens.Seq.without ~token:LPAREN
      |> Tokens.Seq.without ~token:RPAREN
  in
  { vb with
    pvb_legacy_modes = No_modes
  ; pvb_modes = No_modes
  ; pvb_ret_modes = No_modes
  ; pvb_tokens =
      tokens_without_pat_modes
      |> Modes.remove_from_tokens vb.pvb_legacy_modes
      |> Modes.remove_from_tokens vb.pvb_ret_modes
  }
;;

let is_curry_attr attr = attr.attr_name.txt = [ "extension"; "curry" ]

let without_curry_attr attrs =
  match attrs with
  | Attributes { attributes; loc; tokens }
    when List.exists is_curry_attr attributes ->
    (match List.find_opt is_curry_attr attributes with
     | None -> attrs
     | Some { attr_loc; _ } ->
       let not_curry a = not (is_curry_attr a) in
       let attributes = List.filter not_curry attributes in
       let tokens =
         (* N.B. there could a comment inside the [@extension.curry] attribute
            ... but I think we're ok with dropping it. *)
         let before, rem =
           Tokens.Seq.split_on_child ~pos:attr_loc.loc_start tokens
         in
         before @ List.tl rem
       in
       Attributes { attributes; loc; tokens })
  | _ -> attrs
;;

let get_jkind_annotation_tokens jk =
  Result.get_ok (Tokens_of_tree.jkind_annotation jk)
;;

let get_jkind_annotation_comments jk =
  get_jkind_annotation_tokens jk |> List.filter Tokens.is_comment
;;

module Arrow_arg = struct
  let rewrite_implicit_src_pos aa =
    let typ = aa.aa_type in
    match aa.aa_lbl, typ.ptyp_desc with
    | Labelled lbl, Ptyp_extension ext when Implicit_source_pos.is_call_pos ext
      ->
      let aa_type = Implicit_source_pos.mk_typ typ in
      { aa with
        aa_type
      ; aa_lbl = Optional lbl
      ; aa_tokens =
          { Tokens.desc = Token (QUESTION, false); pos = aa.aa_loc.loc_start }
          :: aa.aa_tokens
      }
    | _ -> aa
  ;;

  let erase_modes aa =
    let aa_tokens =
      let open Modes_and_modalities in
      Modes.remove_from_tokens aa.aa_legacy_modes aa.aa_tokens
      |> Modes.remove_from_tokens aa.aa_modes
    in
    { aa with aa_legacy_modes = No_modes; aa_modes = No_modes; aa_tokens }
  ;;

  let erase aa = rewrite_implicit_src_pos aa |> erase_modes
end

let rec unboxed_type { Longident.desc; tokens } : Longident.t =
  let sub lid = { lid with Location.txt = unboxed_type lid.Location.txt } in
  match desc with
  | Lident Str_trailing_hash s ->
    { desc = Lident (Str s)
    ; tokens = Tokens.Seq.without ~token:HASH_SUFFIX tokens
    }
  | Ldot (lid, ({ txt = Str_trailing_hash s; _ } as name)) ->
    { desc = Ldot (sub lid, { name with txt = Str s })
    ; tokens = Tokens.Seq.without ~token:HASH_SUFFIX tokens
    }
  | Lident _ -> { desc; tokens }
  | Ldot (lid, s) -> { desc = Ldot (sub lid, s); tokens }
  | Lapply (l1, l2) -> { desc = Lapply (sub l1, sub l2); tokens }
;;

let core_type ct =
  match ct.ptyp_desc with
  | Ptyp_arrow at ->
    let tokens =
      let open Modes_and_modalities in
      Modes.remove_from_tokens at.codom_legacy_modes ct.ptyp_tokens
      |> Modes.remove_from_tokens at.codom_modes
    in
    let attrs = without_curry_attr ct.ptyp_attributes in
    { ct with
      ptyp_desc =
        Ptyp_arrow
          { at with codom_legacy_modes = No_modes; codom_modes = No_modes }
    ; ptyp_attributes = attrs
    ; ptyp_tokens = tokens
    }
  | Ptyp_unboxed_tuple cts ->
    (match Tokens.Seq.split ~on:HASHLPAREN ct.ptyp_tokens with
     | before_hlp, hlp :: after_hlp ->
       let inner_tokens, lp_and_after = Tokens.Seq.split ~on:RPAREN after_hlp in
       let inner =
         { ptyp_desc = Ptyp_tuple cts
         ; ptyp_loc = ct.ptyp_loc
         ; ptyp_attributes = No_attributes
         ; ptyp_tokens = inner_tokens
         }
       in
       { ct with
         ptyp_desc = Ptyp_parens inner
       ; ptyp_tokens =
           before_hlp
           @ { hlp with desc = Token (LPAREN, false) }
             :: { desc = Child_node; pos = ct.ptyp_loc.loc_start }
             :: lp_and_after
       }
     | _ -> assert false)
  | Ptyp_any Some jk ->
    let jk_coms = get_jkind_annotation_comments jk in
    { ct with
      ptyp_desc = Ptyp_any None
    ; ptyp_tokens =
        without_child ~at:jk.pjka_loc.loc_start jk_coms ct.ptyp_tokens
        |> Tokens.Seq.without ~token:COLON
    }
  | Ptyp_var (name, Some jk) ->
    let jk_coms = get_jkind_annotation_comments jk in
    { ct with
      ptyp_desc = Ptyp_var (name, None)
    ; ptyp_tokens =
        without_child ~at:jk.pjka_loc.loc_start jk_coms ct.ptyp_tokens
        |> Tokens.Seq.without ~token:COLON
    }
  | Ptyp_alias (aliased_ty, None, Some erasable_jkind) ->
    (* N.B. with the current grammar, there can't be attributes on alias_type,
       so we can just return the child node.

       We do take care to keep the comments (they all move to the end). *)
    let alias_comments = List.filter Tokens.is_comment ct.ptyp_tokens in
    let jk_comments = get_jkind_annotation_comments erasable_jkind in
    { aliased_ty with
      ptyp_tokens = aliased_ty.ptyp_tokens @ alias_comments @ jk_comments
    }
  | Ptyp_alias (aliased_ty, alias, Some jk) ->
    let jk_coms = get_jkind_annotation_comments jk in
    { ct with
      ptyp_desc = Ptyp_alias (aliased_ty, alias, None)
    ; ptyp_tokens =
        without_child ~at:jk.pjka_loc.loc_start jk_coms ct.ptyp_tokens
        |> Tokens.Seq.without ~token:LPAREN
        |> Tokens.Seq.without ~token:RPAREN
        |> Tokens.Seq.without ~token:COLON
    }
  | Ptyp_constr (params, t) ->
    { ct with ptyp_desc = Ptyp_constr (params, Location.map unboxed_type t) }
  | _ -> (* FIXME: [Ptyp_of_kind] *) ct
;;

let bound_ty_var bv =
  match bv.pbtv_kind with
  | None -> bv
  | Some jk ->
    let tokens =
      let base =
        if List.exists (Tokens.is_token ~which:TYPE) bv.pbtv_tokens
        then (* newtype, keep parens *) bv.pbtv_tokens
        else
          bv.pbtv_tokens
          |> Tokens.Seq.without ~token:LPAREN
          |> Tokens.Seq.without ~token:RPAREN
      in
      Tokens.Seq.without ~token:COLON base
      |> without_child
           ~at:jk.pjka_loc.loc_start
           (get_jkind_annotation_comments jk)
    in
    { bv with pbtv_kind = None; pbtv_tokens = tokens }
;;

let ptype_param p =
  match p.ptp_jkind with
  | None -> p
  | Some jk ->
    let tokens =
      Tokens.Seq.without ~token:COLON p.ptp_tokens
      |> without_child
           ~at:jk.pjka_loc.loc_start
           (get_jkind_annotation_comments jk)
    in
    { p with ptp_jkind = None; ptp_tokens = tokens }
;;

let jkind_to_attr jk =
  let rec desc_to_attr = function
    | Pjk_parens desc -> desc_to_attr desc
    | Pjk_abbreviation
        { txt =
            { desc = Lident Str ("immediate" | "immediate64" as s)
            ; tokens = lid_toks
            }
        ; loc
        } ->
      let attr =
        Attributes.mk_empty_payload
          ~attr_loc:jk.pjka_loc
          ~name_loc:loc
          (s, Tokens.replace_first_child ~subst:lid_toks jk.pjka_tokens)
      in
      Some attr
    | _ -> None
  in
  desc_to_attr jk.pjka_desc
;;

module Type_declaration = struct
  let erase_jkind_annot td =
    match td.ptype_jkind_annotation with
    | None -> td
    | Some jk ->
      match jkind_to_attr jk with
      | None ->
        (* Easy case: remove the subtree, keeping its comments *)
        let jk_comments = get_jkind_annotation_comments jk in
        let tokens =
          without_child ~at:jk.pjka_loc.loc_start jk_comments td.ptype_tokens
          |> Tokens.Seq.without ~token:COLON
        in
        { td with ptype_jkind_annotation = None; ptype_tokens = tokens }
      | Some attr ->
        (* More work: converted to an attr, add it to the list.

           [Comment] tokens from the jkind are now stored in [attr] so we can
           blindly remove the [Child_node] corresponding to [jk]. *)
        let tokens =
          without_child ~at:jk.pjka_loc.loc_start [] td.ptype_tokens
          |> Tokens.Seq.without ~token:COLON
        in
        let attrs, tokens =
          let child =
            { Tokens.desc = Child_node; pos = attr.attr_loc.loc_start }
          in
          match td.ptype_attributes with
          | Attributes { attributes; loc; tokens = attrs_tokens } ->
            ( Attributes
                { attributes = attr :: attributes
                ; loc
                ; tokens = child :: attrs_tokens
                }
            , tokens )
          | No_attributes ->
            ( Attributes
                { attributes = [ attr ]
                ; loc = attr.attr_loc
                ; tokens = [ child ]
                }
            , tokens @ [ child ] )
        in
        { td with
          ptype_jkind_annotation = None
        ; ptype_attributes = attrs
        ; ptype_tokens = tokens
        }
  ;;

  let no_unboxed_rec td =
    match td.ptype_kind with
    | Ptype_record_unboxed_product lbls ->
      { td with
        ptype_kind = Ptype_record lbls
      ; ptype_tokens =
          Tokens.Seq.search_and_replace [ HASHLBRACE, LBRACE ] td.ptype_tokens
      }
    | _ -> td
  ;;

  let erase td = no_unboxed_rec td |> erase_jkind_annot
end

let value_description vd =
  { vd with
    pval_modalities = No_modalities
  ; pval_tokens =
      Modes_and_modalities.Modalities.remove_from_tokens
        vd.pval_modalities
        vd.pval_tokens
  }
;;

module Globalized = struct
  let of_global_ global_typ parent_tokens =
    match Tokens.Seq.split ~on:GLOBAL parent_tokens with
    | before_global, global :: after_global ->
      let tokens = before_global @ after_global in
      let typ_loc = global_typ.ptyp_loc in
      let globalized_attr =
        let loc = { typ_loc with loc_start = typ_loc.loc_end } in
        let attr =
          Attributes.mk_empty_payload
            ~attr_loc:loc
            ~name_loc:loc
            ("globalized", [ global (* that's a lie, correct = LIDENT *) ])
        in
        Attributes
          { attributes = [ attr ]
          ; loc
          ; tokens = [ { desc = Child_node; pos = loc.loc_start } ]
          }
      in
      let globalized_typ =
        let tokens, attrs =
          (* We're only called on field decls and cstr arguments, which do not
             accept attr on the typ part, so we can safely use [Attrs.add]. *)
          Attributes.add
            global_typ.ptyp_tokens
            global_typ.ptyp_attributes
            globalized_attr
        in
        { global_typ with ptyp_attributes = attrs; ptyp_tokens = tokens }
      in
      let parens_typ =
        Ast_helper.Typ.mk
          (Ptyp_parens globalized_typ)
          ~tokens:
            Tokens.
              [ { desc = Token (LPAREN, false); pos = typ_loc.loc_start }
              ; { desc = Child_node; pos = typ_loc.loc_start }
              ; (* ctyp *) { desc = Token (RPAREN, false)
                ; pos = typ_loc.loc_end
                }
              ]
      in
      parens_typ, tokens
    | _ -> assert false
  ;;
end

module Label_declaration = struct
  let erase_modalities lbl =
    { lbl with
      pld_modalities = No_modalities
    ; pld_tokens =
        Modes_and_modalities.Modalities.remove_from_tokens
          lbl.pld_modalities
          lbl.pld_tokens
    }
  ;;

  let global_to_at_globalized lbl =
    if not lbl.pld_global
    then lbl
    else
      let typ, tokens = Globalized.of_global_ lbl.pld_type lbl.pld_tokens in
      { lbl with pld_global = false; pld_type = typ; pld_tokens = tokens }
  ;;

  let erase ca = erase_modalities ca |> global_to_at_globalized
end

module Constructor_argument = struct
  let erase_modalities ca =
    { ca with
      pca_modalities = No_modalities
    ; pca_tokens =
        Modes_and_modalities.Modalities.remove_from_tokens
          ca.pca_modalities
          ca.pca_tokens
    }
  ;;

  let global_to_at_globalized ca =
    if not ca.pca_global
    then ca
    else
      let typ, tokens = Globalized.of_global_ ca.pca_type ca.pca_tokens in
      { ca with pca_global = false; pca_type = typ; pca_tokens = tokens }
  ;;

  let erase ca = erase_modalities ca |> global_to_at_globalized
end

let signature_item si =
  match si.psig_desc with
  | Psig_include (id, modas) ->
    { si with
      psig_desc = Psig_include (id, No_modalities)
    ; psig_tokens =
        Modes_and_modalities.Modalities.remove_from_tokens modas si.psig_tokens
    }
  | _ -> si
;;

let signature sg =
  let tokens =
    Modes_and_modalities.Modalities.remove_from_tokens
      sg.psg_modalities
      sg.psg_tokens
  in
  let items, tokens =
    Synced_progress.filter sg.psg_items tokens ~drop:(fun si ->
      match si.psig_desc with
      | Psig_jkind _ ->
        Tokens_of_tree.signature_item si
        |> Result.get_ok
        |> List.filter Tokens.is_comment
        |> Option.some
      | _ -> None)
  in
  { sg with
    psg_items = items
  ; psg_modalities = No_modalities
  ; psg_tokens = tokens
  }
;;

let no_kind_constraint wc toks =
  let remove_stale_ands toks =
    (* annoying case:
       {[
         S with kind (* cmt0 *) and type
            and kind (* cmt1 *) and type
            and (* cmt2 *) kind
       ]}
       once the kind constraints are removed we end up with:
       {[
         S with (* cmt0 *) and type and (* cmt1 *) and type and (* cmt2 *)
       ]}
       We could do a fwd pass and then remove a potential last dangling and, but
       that would give us
       {[
         S with (* cmt0 *) type and (* cmt1 *) type (* cmt2 *)
       ]}
       Whereas the following gives:
       {[
         S with (* cmt0 *) type (* cmt1 *) and type (* cmt2 *)
       ]}
       (which I believe to be more correct).

       Admittedly, this is splitting hairs. *)
    let rec aux first = function
      | [] -> true, []
      | t :: ts ->
        match t.Tokens.desc with
        | Child_node ->
          let _, ts = aux false ts in
          false, t :: ts
        | Token (AND, _) ->
          let drop, ts = aux first ts in
          true, if drop || first then ts else t :: ts
        | _ ->
          let drop, ts = aux first ts in
          drop, t :: ts
    in
    let _, tokens = aux true toks in
    tokens
  in
  let constrs, tokens =
    Synced_progress.filter
      ~drop:(fun (wc : with_constraint) ->
        match wc.wc_desc with
        | Pwith_jkind _ | Pwith_jkindsubst _ ->
          Tokens_of_tree.with_constraint wc
          |> Result.get_ok
          |> List.filter Tokens.is_comment
          |> Option.some
        | _ -> None)
      wc
      toks
  in
  constrs, remove_stale_ands tokens
;;

let functor_parameter fp =
  let open Modes_and_modalities in
  match fp.pfp_desc with
  | Unit | Named (_, _, No_modes) | Unnamed (_, No_modes) -> fp
  | Named (name, mty, modes) ->
    { fp with
      pfp_desc = Named (name, mty, No_modes)
    ; pfp_tokens = Modes.remove_from_tokens modes fp.pfp_tokens
    }
  | Unnamed (mty, modes) ->
    { fp with
      pfp_desc = Unnamed (mty, No_modes)
    ; pfp_tokens = Modes.remove_from_tokens modes fp.pfp_tokens
    }
;;

let rec module_type mt =
  let open Modes_and_modalities in
  match mt.pmty_desc with
  | Pmty_functor (attrs, params, mty, modes) ->
    { mt with
      pmty_desc = Pmty_functor (attrs, params, mty, No_modes)
    ; pmty_tokens = Modes.remove_from_tokens modes mt.pmty_tokens
    }
  | Pmty_functor_type (params, mty, modes) ->
    { mt with
      pmty_desc = Pmty_functor_type (params, mty, No_modes)
    ; pmty_tokens = Modes.remove_from_tokens modes mt.pmty_tokens
    }
  | Pmty_with (mty, wcs) ->
    (match Tokens.Seq.split ~on:WITH mt.pmty_tokens with
     | _, [] -> assert false
     | pre, with_ :: suff ->
       match no_kind_constraint wcs suff with
       | [], suff ->
         let tokens, merged_attributes =
           Attributes.merge (pre @ suff) mt.pmty_attributes mty.pmty_attributes
         in
         (* Explicit recursion for the same reason as [fold_into] above. *)
         module_type
           { mty with
             pmty_attributes = merged_attributes
           ; pmty_tokens =
               Tokens.replace_first_child ~subst:mty.pmty_tokens tokens
           }
       | wcs, suff ->
         { mt with
           pmty_desc = Pmty_with (mty, wcs)
         ; pmty_tokens = pre @ with_ :: suff
         })
  | _ -> mt
;;

let module_declaration md =
  let open Modes_and_modalities in
  let pmd_name = Modalities.remove_from_name md.pmd_name in
  let pmd_body, pmd_tokens =
    match md.pmd_body with
    | With_params (params, mty, modes) ->
      ( With_params (params, mty, No_modes)
      , Modes.remove_from_tokens modes md.pmd_tokens )
    | Without_params (mty, modas) ->
      ( Without_params (mty, No_modalities)
      , Modalities.remove_from_tokens modas md.pmd_tokens )
  in
  { md with pmd_name; pmd_body; pmd_tokens }
;;

let module_binding mb =
  let open Modes_and_modalities in
  let pmb_name = Modes.remove_from_name mb.pmb_name in
  let pmb_tokens = Modes.remove_from_tokens mb.pmb_modes mb.pmb_tokens in
  { mb with pmb_name; pmb_modes = No_modes; pmb_tokens }
;;

let module_expr me =
  match me.pmod_desc with
  | Pmod_constraint (e, mt, modes) ->
    { me with
      pmod_desc = Pmod_constraint (e, mt, No_modes)
    ; pmod_tokens =
        Modes_and_modalities.Modes.remove_from_tokens modes me.pmod_tokens
    }
  | _ -> me
;;

let structure st =
  let items, tokens =
    Synced_progress.filter st.pst_items st.pst_tokens ~drop:(fun si ->
      match si.pstr_desc with
      | Pstr_jkind _ ->
        Tokens_of_tree.structure_item si
        |> Result.get_ok
        |> List.filter Tokens.is_comment
        |> Option.some
      | _ -> None)
  in
  { st with pst_items = items; pst_tokens = tokens }
;;
