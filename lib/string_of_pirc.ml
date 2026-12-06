open Ast
open Codegen
open Pirc

let rec string_of_pirc (program : intermediate_toplevel list) : string =
  let program = !Intermediate_codegen.codegened_functions @ program in
  String.concat "\n" (List.map string_of_pirctld program)

and string_of_pirctld (tld : intermediate_toplevel) : string =
  match tld with
  | IRInlineC str -> str
  | IRInclude lib -> Printf.sprintf "#include %s" lib
  | IRTypedef (typename, typ) ->
      Printf.sprintf "typedef %s %s;" typename (string_of_pirctype typ)
  | IRFundef
      {
        name : string;
        args : intermediate_vardesc list;
        retype : intermediate_type;
        lebody : intermediate_command;
      } ->
      Printf.sprintf "%s %s(%s){\n%s\n}"
        (string_of_pirctype retype)
        name
        (string_of_vardesc_list args)
        (string_of_pircommand lebody)
  (*
  | IRVardef of {
      name : string;
      typ : intermediate_type;
      expr : intermediate_expression;
    }
  | IRExtern of intermediate_vardesc
  | IRTLSkip
  *)
  | _ -> "<unstringifiable " ^ show_intermediate_toplevel tld ^ ">"

and string_of_pirctype (typ : intermediate_type) : string =
  match typ with
  | IRInt 0 | IRVoid -> "void"
  | IRInt 8 -> "int64_t"
  | IRInt 4 -> "int32_t"
  | IRInt 2 -> "int16_t"
  | IRInt 1 -> "int8_t"
  | IRInt _ -> failwith "the unknown integer"
  (*
  | IRBool
  | Funtype of intermediate_type list * intermediate_type
      (** types of args, return type *)
  | Pointertype of intermediate_type
  | Structtype of string * intermediate_definition list
  | Vararg
  | Infer
  *)
  | IRLambdatype _ -> "__perk_closure*"
  | _ -> "<unstringifiable type " ^ show_intermediate_type typ ^ ">"

and string_of_vardesc_list (vardescs : intermediate_vardesc list) : string =
  String.concat ", " (List.map string_of_vardesc vardescs)

and string_of_vardesc (vardesc : intermediate_vardesc) : string =
  Printf.sprintf "%s %s" vardesc.name (string_of_pirctype vardesc.typ)

and string_of_pircommand (cmd : intermediate_command) =
  match cmd with
  | IRInlineC cstr -> cstr
  | IRSkip -> ";"
  | IRBlock cmd -> Printf.sprintf "{\n%s\n}" (string_of_pircommand cmd)
  | IRAssign { lhs : intermediate_expression; rhs : intermediate_expression } ->
      Printf.sprintf "%s = %s;" (string_of_pircexp lhs) (string_of_pircexp rhs)
  | IRIf
      {
        guard : intermediate_expression;
        branch_true : intermediate_command;
        branch_false : intermediate_command;
      } ->
      Printf.sprintf "if (%s) %s else %s" (string_of_pircexp guard)
        (string_of_pircommand branch_true)
        (string_of_pircommand branch_false)
  | IRFor
      {
        init : intermediate_command;
        guard : intermediate_expression;
        increment : intermediate_command;
        body : intermediate_command;
      } ->
      Printf.sprintf "for (%s %s %s) %s"
        (string_of_pircommand init)
        (string_of_pircexp guard)
        (string_of_pircommand increment)
        (string_of_pircommand body)
  | IRWhile { guard : intermediate_expression; body : intermediate_command } ->
      Printf.sprintf "while (%s) %s" (string_of_pircexp guard)
        (string_of_pircommand body)
  | IRDef
      { name : string; typ : intermediate_type; exp : intermediate_expression }
    ->
      Printf.sprintf "%s %s = %s;" (string_of_pirctype typ) name
        (string_of_pircexp exp)
  | IRExpr exp -> Printf.sprintf "%s;" (string_of_pircexp exp)
  | IRSeq cmds -> String.concat "\n" (List.map string_of_pircommand cmds)
  | IRReturn None -> "return;"
  | IRReturn (Some expr) -> Printf.sprintf "return %s;" (string_of_pircexp expr)
  | IRBreak -> "break;"
  | IRContinue -> "continue;"
  | IRCreateClosure
      {
        variable_name : string;
        fun_name : string;
        capture_list : intermediate_vardesc list;
      } ->
      let envtype = envtype_of_pirctype capture_list in
      Printf.sprintf
        "__perk_closure* %s = alloclabmd(sizeof(%s), %s, (void*)&((%s) {%s}));"
        variable_name envtype fun_name envtype
        (String.concat ", "
           (List.map (fun (x : intermediate_vardesc) -> x.name) capture_list))
(* | _ -> "<unstringifiable command " ^ show_intermediate_command cmd ^ ">" *)

and string_of_pircexp (expr : intermediate_expression) : string =
  match expr with
  | IRBool b -> if b then "1" else "0"
  | IRInt i -> Int.to_string i
  | IRFloat f -> Float.to_string f
  | IRChar c -> Printf.sprintf "'%c'" c
  | IRString s -> Printf.sprintf "\"%s\"" (String.escaped s)
  | IRVar id -> id
  | IRBinop
      { op : binop; e1 : intermediate_expression; e2 : intermediate_expression }
    ->
      Printf.sprintf "%s %s %s" (string_of_pircexp e1) (string_of_binop op)
        (string_of_pircexp e2)
  (*
  | IRPreUnop of {
      op : preunop;
      exp : intermediate_expression;
    }
    *)
  | IRClosure name -> name
  | IRApply
      {
        closure_expr : intermediate_expression;
        params : intermediate_expression list;
      } ->
      Printf.sprintf "%s(%s)"
        (string_of_pircexp closure_expr)
        (string_of_pircparams params)
  | IRApplyLambda
      {
        closure_expr : intermediate_expression;
        params : intermediate_expression list;
      } ->
      let closure_str = string_of_pircexp closure_expr in
      let param_str = string_of_pircparams params in
      let param_str =
        if String.length param_str > 0 then ", " ^ param_str else ""
      in
      Printf.sprintf "%s->func(%s->env%s)" closure_str closure_str param_str
  | _ ->
      "<unstringifiable expression " ^ show_intermediate_expression expr ^ " >"

and string_of_binop = codegen_binop

and string_of_pircparams (params : intermediate_expression list) : string =
  String.concat ", " (List.map string_of_pircexp params)

and envtype_of_pirctype (vardescs : intermediate_vardesc list) : string =
  Printf.sprintf "<unstringifiable type env(%s)>"
    (String.concat ", "
       (List.map (Fun.compose show_intermediate_type (fun v -> v.typ)) vardescs))
