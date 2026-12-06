open Ast
open Pirc
open Typecheck

let codegened_functions : intermediate_toplevel list ref = ref []

let add_toplevel_decl (tld : intermediate_toplevel) : unit =
  codegened_functions := tld :: !codegened_functions

type expression_and_aux = {
  expression : intermediate_expression;
  aux : intermediate_command list;
}

type expressions_and_aux = {
  expressions : intermediate_expression list;
  aux : intermediate_command list;
}

let withaux (aux : intermediate_command list) (e : intermediate_expression) =
  { expression = e; aux }

let noaux = withaux []

let rec ircg_program (ast : topleveldef_a list) : intermediate_toplevel list =
  Pirc_typegen.generate_types ()
  |> List.iter (fun (tr : Pirc_typegen.type_record) ->
      Pirc_typegen.show_type_record tr |> Printf.printf "%s\n");
  List.map ircg_topleveldef ast

and ircg_topleveldef (tldf : topleveldef_a) : intermediate_toplevel =
  match ( $ ) tldf with
  | InlineC s -> IRInlineC s
  | Import path -> IRInclude path
  | Extern (ident, typ) -> IRExtern { name = ident; typ = ircg_type typ }
  | Pretend (_ident, _typ) ->
      IRTLSkip
      (* Pretend is skipped in C *)
      (* avognate SONO IL PRETENDENTE COSA SE DICO NON SONO COME LE LONTRE *)
  | Def (desc, _typ2) ->
      let (typ, id), exp = desc in
      let ace_aux = ircg_expression exp in
      (* TODO: Check this, the original codegen does weird things - nutritionist of the coq *)
      if not (List.is_empty ace_aux.aux) then
        failwith "You are at top level, you shouldn't be allowed to do things"
      else
        IRVardef { name = id; typ = ircg_type typ; expr = ace_aux.expression }
  | Fundef (def, kind, public) ->
      let ftyp, fname, fparams, fbody = def in
      IRFundef
        {
          name = fname;
          args = ircg_vardesc_list fparams;
          retype = ircg_type ftyp;
          lebody = ircg_command fbody;
        }
  | PolymorphicFundef (def, kind, typ) -> failwith "ummamma che casino ajudame"
  | Archetype (ident, declorfuns) -> failwith "not implemented 3"
  | Model (ident, archetypes, deforfuns) -> failwith "not implemented 4"
  | Struct (name, defs, attrs) -> failwith "not implemented 5"
  | ADT (name, args, type_param) -> failwith "not implemented 6"
  | TLSkip -> IRTLSkip
  | Open _path ->
      failwith "Opens should have been handled before reaching this point"

and ircg_type (t : perktype) : intermediate_type =
  match discard_type_aq t with
  | INum size -> IRInt size
  | Basetype name -> (
      match name with
      | "void" -> IRVoid
      | _ ->
          if is_integral t then IRInt (get_type_length t)
          else failwith "unknown modulus")
  | Lambdatype (args, return, _freevars) ->
      IRLambdatype
        {
          (***)
          arguments = List.map ircg_type args;
          retype = ircg_type return;
        }
  (*
  | Funtype of perktype list * perktype  (** types of args, return type *)
  | Pointertype of perktype
  | Arraytype of perktype * int option
  | Structtype of string * perkdef list
  | ArcheType of perkident * perkdecl list
  | Modeltype of
      perkident
      * perkident list
      * (perktype_attribute list * perkdecl) list
      * perktype list
      * perkident list
    (* name, archetypes, fields (with access attributes), constructor_params, member functions*)
  | AlgebraicType of
      perkident * (perkident * perktype list) list * perktype option
  | PolyADTPlaceholder of perkident * perktype
  | Optiontype of perktype
  | Tupletype of perktype list
  | ArchetypeSum of perktype list
  | Vararg
  | Infer
  *)
  | _ ->
      failwith
        ("calling unimplemented ircg_type "
        ^ show_perktype_partial (discard_type_aq t))

and ircg_expression (e : expr_a) : expression_and_aux =
  match ( $ ) e with
  (*
  | Nothing of perktype
  | Something of expr_a * perktype
  | Bool of bool
  *)
  | Int i -> IRInt i |> noaux
  (*
  | Float of float
  | Char of char
  *)
  | String str -> IRString str |> noaux
  | Var ident -> IRVar ident |> noaux
  (*
  | PolymorphicVar of perkident * perktype
  *)
  | Apply (functional, params, typ) -> (
      let functional_aux = ircg_expression functional in
      let param_aux = ircg_expr_list params in

      (* If the type parameter in Apply is Some, this is a lambda call, which is treated differently for compilation *)
      match typ with
      | None ->
          IRApply
            {
              closure_expr = functional_aux.expression;
              params = param_aux.expressions;
            }
          |> withaux (functional_aux.aux @ param_aux.aux)
      | Some _ ->
          IRApplyLambda
            {
              closure_expr = functional_aux.expression;
              params = param_aux.expressions;
            }
          |> withaux (functional_aux.aux @ param_aux.aux))
  | Binop (binop, lhs, rhs) ->
      let ace_aux1 = ircg_expression lhs in
      let ace_aux2 = ircg_expression rhs in
      IRBinop { op = binop; e1 = ace_aux1.expression; e2 = ace_aux2.expression }
      |> withaux (ace_aux1.aux @ ace_aux2.aux)
  | PreUnop (op, expr, _typ) ->
      let ace_aux = ircg_expression expr in
      IRPreUnop { op; exp = ace_aux.expression } |> withaux ace_aux.aux
  | PostUnop (op, expr) ->
      let ace_aux = ircg_expression expr in
      IRPostUnop { op; exp = ace_aux.expression } |> withaux ace_aux.aux
  | Lambda (retype, args, body, free_variables, lambda_name) ->
      let fun_name = Utils.fresh_var "lambda" in
      let new_fun : intermediate_toplevel =
        (* TODO: Add environment to parameters and pick them up on call *)
        IRFundef
          {
            name = fun_name;
            args = ircg_vardesc_list args;
            retype = ircg_type retype;
            lebody = ircg_command body;
          }
      in
      add_toplevel_decl new_fun;
      let closure_name = Utils.fresh_var "closure" in
      IRClosure closure_name
      |> withaux
           [
             IRCreateClosure
               {
                 variable_name = closure_name;
                 fun_name;
                 capture_list =
                   List.map
                     (fun x -> { name = snd x; typ = fst x |> ircg_type })
                     free_variables;
               };
           ]
  (*
  | Parenthesised of expr_a
  | Subscript of expr_a * expr_a
  | TupleSubscript of expr_a * int
  | Summon of perkident * expr_a list
  | Make of perkident * (perkident * expr_a) list
  | Access of expr_a * perkident * perktype option * perktype option
  | Tuple of expr_a list * perktype option
  | As of expr_a * perktype list * perktype option
  | Array of expr_a list  (** Cast ((from_type, to_type), expression)*)
  | Cast of (perktype * perktype) * expr_a
  | Sizeof of perktype
  | IfThenElseExpr of expr_a * expr_a * expr_a
  *)
  | _ -> failwith ("calling unimplemented ircg_expression " ^ show_expr_a e)

and ircg_command (cmd : command_a) : intermediate_command =
  match ( $ ) cmd with
  | InlineCCmd s -> IRInlineC s
  | DefCmd (def, typ) ->
      let (typ, id), exp = def in
      let exp_aux = ircg_expression exp in
      IRSeq
        (exp_aux.aux
        @ [ IRDef { name = id; typ = ircg_type typ; exp = exp_aux.expression } ]
        )
  | Block cmd -> IRBlock (ircg_command cmd)
  | Assign (lhs, rhs, _, _) ->
      let lhs_aux = ircg_expression lhs in
      let rhs_aux = ircg_expression rhs in

      IRSeq
        (lhs_aux.aux @ rhs_aux.aux
        @ [
            IRAssign
              {
                (***)
                lhs = lhs_aux.expression;
                rhs = rhs_aux.expression;
              };
          ])
  | Seq (cmd1, cmd2) -> IRSeq [ ircg_command cmd1; ircg_command cmd2 ]
  | IfThenElse (guard, thenbranch, elsebranch) ->
      let guard_aux = ircg_expression guard in

      IRSeq
        (guard_aux.aux
        @ [
            IRIf
              {
                guard = guard_aux.expression;
                branch_true = ircg_command thenbranch;
                branch_false = ircg_command elsebranch;
              };
          ])
      (*
    | Whiledo of expr_a * command_a
    | Dowhile of expr_a * command_a
    | For of command_a * expr_a * command_a * command_a
    *)
  | Expr expr ->
      let expr_aux = ircg_expression expr in
      IRSeq (expr_aux.aux @ [ IRExpr expr_aux.expression ])
  (*
  | Switch of expr_a * (expr_a * command_a) list
  | Skip
  | Banish of perkident
  *)
  | Return None -> IRReturn None
  | Return (Some expr) ->
      let expr_aux = ircg_expression expr in
      IRSeq (expr_aux.aux @ [ IRReturn (Some expr_aux.expression) ])
  | Break -> IRBreak
  | Continue -> IRContinue
  (*
  | Match of expr_a * match_entry_a list * perktype option
  *)
  | _ ->
      failwith
        ("calling unimplemented ircg_command" ^ show_command_t (( $ ) cmd))

and ircg_vardesc (vardesc : perkvardesc) : intermediate_vardesc =
  let typ, name = vardesc in
  { name; typ = ircg_type typ }

and ircg_vardesc_list (params : perkvardesc list) : intermediate_vardesc list =
  List.map ircg_vardesc params

and ircg_expr_list (exprs : expr_a list) : expressions_and_aux =
  let with_auxes : expression_and_aux list = List.map ircg_expression exprs in
  {
    expressions = List.map (fun x -> x.expression) with_auxes;
    aux =
      List.map (fun (x : expression_and_aux) -> x.aux) with_auxes
      |> List.flatten;
  }
