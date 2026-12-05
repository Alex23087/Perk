(* Intermediate representition, of your condition.... if you show me where it
    hurtssss 🐍 *)
open Ast
(** PIRC: Perk Intermediate Representation for C *)

type intermediate_toplevel =
  | IRInlineC of string
  | IRInclude of string
  | IRTypedef of string * intermediate_type
  | IRFundef of {
      name : string;
      args : intermediate_vardesc list;
      retype : intermediate_type;
      lebody : intermediate_command;
    }
  | IRVardef of {
      name : string;
      typ : intermediate_type;
      expr : intermediate_expression;
    }
  | IRExtern of intermediate_vardesc
  | IRTLSkip
[@@deriving show, eq]

and intermediate_vardesc = {
  name : string;
  typ : intermediate_type;
}
[@@deriving show, eq]

and intermediate_definition = {
  vardesc : intermediate_vardesc;
  e : intermediate_expression;
}
[@@deriving show, eq]

and intermediate_type =
  | IRVoid
  | IRInt of int
  | IRBool
  | Funtype of intermediate_type list * intermediate_type
      (** types of args, return type *)
  | Pointertype of intermediate_type
  | Structtype of string * intermediate_definition list
  | Vararg
  | Infer
[@@deriving show, eq]

(* reinoud the unbound modulus *)
and intermediate_expression =
  | IRBool of bool
  | IRInt of int
  | IRFloat of float
  | IRChar of char
  | IRString of string
  | IRVar of string
  | IRBinop of {
      op : binop;
      e1 : intermediate_expression;
      e2 : intermediate_expression;
    }
  | IRPreUnop of {
      op : preunop;
      exp : intermediate_expression;
    }
  | IRClosure of {
      fun_name : string;
      capture_list : string list;
    }
  | IRApply of {
      closure_expr : intermediate_expression;
      params : intermediate_expression list;
    }
[@@deriving show, eq]

(* | IRPoncino *)
and intermediate_command =
  | IRInlineC of string
  | IRSkip
  | IRBlock of intermediate_command
  | IRAssign of {
      lhs : intermediate_expression;
      rhs : intermediate_expression;
    }
  | IRIf of {
      guard : intermediate_expression;
      branch_true : intermediate_command;
      branch_false : intermediate_command;
    }
  | IRFor of {
      init : intermediate_command;
      guard : intermediate_expression;
      increment : intermediate_command;
      body : intermediate_command;
    }
  | IRWhile of {
      guard : intermediate_expression;
      body : intermediate_command;
    }
  | IRDef of {
      name : string;
      typ : intermediate_type;
      exp : intermediate_expression;
    }
  | IRExpr of intermediate_expression
  | IRSeq of intermediate_command * intermediate_command
  | IRReturn of intermediate_expression option (* | IRSuperBowls 🇫🇯 *)
[@@deriving show, eq]
