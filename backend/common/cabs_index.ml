open Cerb_frontend.Cabs
open Cerb_location

type origin =
  | OExpr of cabs_expression
  | OStmt of cabs_statement

type t = (int64, origin) Hashtbl.t

let empty_origin = function
  | CLoc (_, None) -> ()
  | (CLoc (_, Some _)) as loc ->
    failwith @@ "CPARSER_DRIVER(" ^ location_to_string loc ^ ")" ^ " ==> already has origin!"


let rec index_expression get_id map (CabsExpression (loc, expr)) =
  empty_origin loc;
  let id = get_id () in
  let loc' = with_id loc id in
  let expr' =
    let ix_e = index_expression get_id map in
    let ix_s = index_statement get_id map in
    let ix_inits = index_init_list get_id map in
    match expr with
    | CabsEgeneric (e, gas) ->
      let e' = ix_e e in
      let gas' = List.map (function
        | GA_type (t, e) -> GA_type (t, ix_e e)
        | GA_default e -> GA_default (ix_e e)
        ) gas
      in
      CabsEgeneric (e', gas')
    | CabsEsubscript (e1, e2) -> CabsEsubscript (ix_e e1, ix_e e2)
    | CabsEcall (e, es, attrs) -> CabsEcall (ix_e e, List.map ix_e es, attrs)
    | CabsEmemberof (e, i) -> CabsEmemberof (ix_e e, i)
    | CabsEmemberofptr (e, i) -> CabsEmemberofptr (ix_e e, i)
    | CabsEpostincr e -> CabsEpostincr (ix_e e)
    | CabsEpostdecr e -> CabsEpostdecr (ix_e e)
    | CabsEcompound (t, inits) -> CabsEcompound (t, ix_inits inits)
    | CabsEpreincr e -> CabsEpreincr (ix_e e)
    | CabsEpredecr e -> CabsEpredecr (ix_e e)
    | CabsEunary (o, e) -> CabsEunary (o, ix_e e)
    | CabsEsizeof_expr e -> CabsEsizeof_expr (ix_e e)
    | CabsEcast (t, e) -> CabsEcast (t, ix_e e)
    | CabsEbinary (o, e1, e2) -> CabsEbinary (o, ix_e e1, ix_e e2)
    | CabsEcond (e1, e2, e3) -> CabsEcond (ix_e e1, ix_e e2, ix_e e3)
    | CabsEassign (o, e1, e2) -> CabsEassign (o, ix_e e1, ix_e e2)
    | CabsEcomma (e1, e2) -> CabsEcomma (ix_e e1, ix_e e2)
    | CabsEassert e -> CabsEassert (ix_e e)
    | CabsEva_start (e, i) -> CabsEva_start (ix_e e, i)
    | CabsEva_copy (e1, e2) -> CabsEva_copy (ix_e e1, ix_e e2)
    | CabsEva_arg (e, t) -> CabsEva_arg (ix_e e, t)
    | CabsEva_end e -> CabsEva_end (ix_e e)
    | CabsEprint_type e -> CabsEprint_type (ix_e e)
    | CabsEbmc_assume e -> CabsEbmc_assume (ix_e e)
    | CabsEgcc_statement ss -> CabsEgcc_statement (List.map ix_s ss)
    | CabsEcondGNU (e1, e2) -> CabsEcondGNU (ix_e e1, ix_e e2)
    | CabsEbuiltinGNU (GNUbuiltin_choose_expr (e1, e2, e3)) ->
      CabsEbuiltinGNU (GNUbuiltin_choose_expr (ix_e e1, ix_e e2, ix_e e3))
    | CabsEident _
    | CabsEconst _
    | CabsEstring _
    | CabsEsizeof_type _
    | CabsEalignof _
    | CabsEoffsetof _
    | CabsEbuiltinGNU (GNUbuiltin_types_compatible_p _)
      -> expr
  in
  let e = CabsExpression (loc', expr') in
  Hashtbl.replace map id (OExpr e);
  e

and index_statement get_id map (CabsStatement (loc, attrs, stmt)) =
  empty_origin loc;
  let id = get_id () in
  let loc' = with_id loc id in
  let stmt' =
    let ix_e = index_expression get_id map in
    let ix_s = index_statement get_id map in
    let ix_d = index_declaration get_id map in
    match stmt with
    | CabsSlabel (i, s) -> CabsSlabel (i, ix_s s)
    | CabsScase (e, s) -> CabsScase (ix_e e, ix_s s)
    | CabsSdefault s -> CabsSdefault (ix_s s)
    | CabsSblock ss -> CabsSblock (List.map ix_s ss)
    | CabsSdecl d -> CabsSdecl (ix_d d)
    | CabsSexpr e -> CabsSexpr (ix_e e)
    | CabsSif (e, s1, s2) -> CabsSif (ix_e e, ix_s s1, Option.map ix_s s2)
    | CabsSswitch (e, s) -> CabsSswitch (ix_e e, ix_s s)
    | CabsSwhile (e, s) -> CabsSwhile (ix_e e, ix_s s)
    | CabsSdo (e, s) -> CabsSdo (ix_e e, ix_s s)
    | CabsSfor (clause, e1, e2, s) ->
      let clause' = match clause with
        | Some (FC_expr e) -> Some (FC_expr (ix_e e))
        | Some (FC_decl (loc, d)) -> Some (FC_decl (loc, ix_d d))
        | None -> None
      in
      CabsSfor (clause', Option.map ix_e e1, Option.map ix_e e2, ix_s s)
    | CabsSreturn e -> CabsSreturn (Option.map ix_e e)
    | CabsSpar ss -> CabsSpar (List.map ix_s ss)
    | CabsScaseGNU (e1, e2, s) -> CabsScaseGNU (ix_e e1, ix_e e2, ix_s s)
    | CabsSmarker s -> CabsSmarker (ix_s s)
    | CabsSnull
    | CabsSgoto _
    | CabsScontinue
    | CabsSbreak
    | CabsSasm _ -> stmt
  in
  let s = CabsStatement (loc', attrs, stmt') in
  Hashtbl.replace map id (OStmt s);
  s

and index_initializer get_id map = function
  | Init_expr e -> Init_expr (index_expression get_id map e)
  | Init_list (loc, inits) -> Init_list (loc, index_init_list get_id map inits)

and index_init_list get_id map = List.map @@ function (des, init) ->
    let des' = index_designator get_id map des in
    let init' = index_initializer get_id map init in
    des', init'

and index_designator get_id map = Option.map @@ List.map @@ function
  | Desig_array e -> Desig_array (index_expression get_id map e)
  | Desig_member i -> Desig_member i

and index_declaration get_id map = function
    | Declaration_base (attrs, spc, declarators) ->
      let declarators' = List.map (function
        | InitDecl (loc, d, Some init) ->
          let init' = index_initializer get_id map init in
          InitDecl (loc, d, Some init')
        | d -> d
      ) declarators
      in
      Declaration_base (attrs, spc, declarators')
    | (Declaration_static_assert _) as d -> d

let index_translation_unit (TUnit u) =
  let map = Hashtbl.create 0 in
  let count = ref Int64.zero in
  let get_id () =
    let id = !count in
    count := Int64.succ id;
    id
  in
  let u' = List.map (function
      | EDecl_func (FunDef (loc, attrs, spc, decl, stmt)) ->
        let stmt' = index_statement get_id map stmt in
        EDecl_func (FunDef (loc, attrs, spc, decl, stmt'))
      | ed -> ed
    ) u in
  TUnit u', map

let find = Hashtbl.find
let find_opt = Hashtbl.find_opt

