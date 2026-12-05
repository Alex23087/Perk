open Ast
open Pirc
open Typecheck

let rec ircg_program (ast : topleveldef_a list) : intermediate_toplevel list =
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
      (* TODO: Check this, the original codegen does weird things *)
      IRVardef { name = id; typ = ircg_type typ; expr = ircg_expression exp }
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
  | Basetype name -> (match name with
    | "void" -> IRVoid
    | _ -> (if is_integral t then (
      IRInt (get_type_length t)
    ) else failwith "unknown modulus"))
(*
  | Funtype of perktype list * perktype  (** types of args, return type *)
  | Lambdatype of
      perktype list
      * perktype
      * perkvardesc list (* last member is free var list *)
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
  | _ -> failwith "calling unimplemented ircg_type"

and ircg_expression (e : expr_a) : intermediate_expression =
  match ($) e with
  (*
  | Nothing of perktype
  | Something of expr_a * perktype
  | Bool of bool
  *)
  | Int i -> IRInt i
  (*
  | Float of float
  | Char of char
  *)
  | String str -> IRString str
  | Var ident -> IRVar ident
  (*
  | PolymorphicVar of perkident * perktype
  *)
  | Apply (functional, params, _typ) ->
    IRApply {
      closure_expr = ircg_expression functional;
      params = ircg_expr_list params;
    }
  (*
  | Binop of binop * expr_a * expr_a
  | PreUnop of preunop * expr_a * perktype option
  | Lambda of
      perktype
      * perkvardesc list
      * command_a
      * perkvardesc list
      * perkident option
  | PostUnop of postunop * expr_a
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
  | _ -> failwith "calling unimplemented ircg_expression"

and ircg_command (cmd : command_a) : intermediate_command =
  match ( $ ) cmd with
  | InlineCCmd s -> IRInlineC s
  | DefCmd (def, typ) ->
      let (typ, id), exp = def in
      IRDef { name = id; typ = ircg_type typ; exp = ircg_expression exp }
  | Block cmd -> IRBlock (ircg_command cmd)
  | Assign (lhs, rhs, _, _) ->
      IRAssign
        {
          (**)
          lhs = ircg_expression lhs;
          rhs = ircg_expression rhs;
        }
  | Seq (cmd1, cmd2) -> IRSeq (ircg_command cmd1, ircg_command cmd2)
  | IfThenElse (guard, thenbranch, elsebranch) ->
    IRIf {
      guard = ircg_expression guard;
      branch_true = ircg_command thenbranch;
      branch_false = ircg_command elsebranch;
    }
    (*
    | Whiledo of expr_a * command_a
    | Dowhile of expr_a * command_a
    | For of command_a * expr_a * command_a * command_a
    *)
  | Expr expr -> IRExpr (ircg_expression expr)
  (*
  | Switch of expr_a * (expr_a * command_a) list
  | Skip
  | Banish of perkident
  *)
  | Return (expr) -> 
    IRReturn (Option.map ircg_expression expr)
  (*
  | Break
  | Continue
  | Match of expr_a * match_entry_a list * perktype option
  *)
  | _ -> failwith "calling unimplemented ircg_command"


and ircg_vardesc (vardesc: perkvardesc): intermediate_vardesc =
  let typ, name = vardesc in
  {
    name;
    typ = ircg_type typ;
  }

  and ircg_vardesc_list (params : perkvardesc list) : intermediate_vardesc list =
  List.map ircg_vardesc params

and ircg_expr_list (exprs: expr_a list): intermediate_expression list =
  List.map ircg_expression exprs