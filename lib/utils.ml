(** Various utilities. *)

open Ast
open Errors
open Error_codes

let fst_4 (x, _, _, _) = x
let snd_4 (_, x, _, _) = x
let fst_3 (x, _, _) = x
let snd_3 (_, x, _) = x
let thrd_3 (_, _, x) = x
let swizzle (x, y) = (y, x)
let hashtbl_forall f h = Hashtbl.fold (fun k v acc -> f k v && acc) h true
let hashtbl_exists f h = Hashtbl.fold (fun k v acc -> f k v || acc) h false

(** shite lazy hack *)
let bind_var_ptr : (perkident -> perktype -> unit) ref = ref (fun _ _ -> ())

let add_constructor_name_ptr : (perkident -> unit) ref = ref (fun _ -> ())
let typecheck_tldf_ptr : (topleveldef_a -> topleveldef_a) ref = ref (fun x -> x)

let type_descriptor_of_perktype_ptr : (perktype -> string) ref =
  ref (fun _ -> "")

(** Filename of the current perk file being processed *)
let fnm = ref ""

(** Internal flag to denote whether the current compilation mode is static *)
let static_compilation : bool ref = ref false

(** Internal flag to enable verbose compilation *)
let verbose : bool ref = ref false

(** Retain temporary files generated during compilation *)
let retain_tmp_files : bool ref = ref false

let include_paths : string list ref = ref [ "/usr/include" ]
let c_compiler : string ref = ref "gcc"
let c_flags : string ref = ref ""

(** Hashtable containing sizes of numerical types - I am the walnut -- goo goo
    g-joob*)
let numerical_sizes : (string, int) Hashtbl.t = Hashtbl.create 10

(** Debug function that can be enabled to track function call numbers. *)
let rec say_here (_msg : string) : unit =
  if !verbose then (
    Printf.printf "%s\n" _msg;
    flush stdout)

(** Utility function to add a parameter (i.e., self) to a type, iff it is a
    functional *)
and add_parameter_to_func (param_type : perktype) (func_type : perktype) :
    perktype =
  match func_type with
  | a, Lambdatype (params, ret, free_vars), d ->
      let new_params = param_type :: params in
      (a, Lambdatype (new_params, ret, free_vars), d)
  | a, Funtype (params, ret), d ->
      let new_params = param_type :: params in
      (a, Funtype (new_params, ret), d)
  | _ -> func_type

(** Utility function to add a parameter (i.e., [self]) to a type, iff it is a
    function *)
and add_parameter_to_func_only (param_type : perktype) (func_type : perktype) :
    perktype =
  match func_type with
  | a, Funtype (params, ret), d ->
      let new_params = param_type :: params in
      (a, Funtype (new_params, ret), d)
  | _ -> func_type

(** Utility function to add a parameter (i.e., [self]) to a type, iff it is a
    function *)
and add_parameter_to_func_2 (param_type : perktype) (func_type : perktype) :
    perktype =
  match func_type with
  | a, Lambdatype (params, ret, free_vars), d ->
      let new_params = List.hd params :: param_type :: List.tl params in
      (a, Lambdatype (new_params, ret, free_vars), d)
  | _ -> func_type

and vararg : perktype = ([], Vararg, [])
and void_type : perktype = ([], Basetype "void", [])
and int_type : perktype = ([], Basetype "int", [])
and float_type : perktype = ([], Basetype "float", [])
and char_type : perktype = ([], Basetype "char", [])
and bool_type : perktype = ([], Basetype "bool", [])
and void_pointer : perktype = ([], Pointertype ([], Basetype "void", []), [])
and pointer_of_type (typ : perktype) : perktype = ([], Pointertype typ, [])

(** Creates a self type for a given name. *)
and self_type (name : perkident) : perktype = ([], Basetype name, [])

and is_unit_type (typ : perktype) : bool =
  match discard_type_aq typ with Basetype "void" -> true | _ -> false

(** Transorms a lambda to a function *)
and func_of_lambda_void (t : perktype) : perktype =
  match t with
  | a, Lambdatype (args, ret, _), q ->
      ( a,
        Funtype (([], Pointertype ([], Basetype "void", []), []) :: args, ret),
        q )
  | _ -> failwith "func_of_lambda_void: not a lambda type"

(** Transforms a function type to a lambda type. *)
and functype_of_lambdatype (t : perktype) : perktype =
  match t with
  | a, Lambdatype (args, ret, _), q -> (a, Funtype (args, ret), q)
  | _ -> failwith "functype_of_lambdatype: not a lambda type"

(** Transforms a lambda type to a function type. *)
and lambdatype_of_func (typ : perktype) : perktype =
  match typ with
  | a, Funtype (params, ret), q ->
      (a, Lambdatype (List.map lambdatype_of_func params, ret, []), q)
  | _ -> typ

(** Transforms a function type with a [self] argument to a lambda type *)
and lambdatype_of_func_with_self (typ : perktype) (selftype : perktype) :
    perktype =
  match typ with
  | a, Funtype (params, ret), q ->
      ( a,
        Lambdatype (selftype :: List.map lambdatype_of_func params, ret, []),
        q )
  | _ -> typ

(** Transforms a function expression with a self argument to a lambda expression
*)
and lambda_expr_of_func_expr_with_self (expr : expr_a) (fromtype : perktype)
    (selftype : perktype) : expr_a =
  match ( $ ) expr with
  | Var _ ->
      annot_copy expr
        (Cast ((fromtype, lambdatype_of_func_with_self fromtype selftype), expr))
  | _ -> expr

(** Transforms a function expression to a lambda expression. *)
and lambda_expr_of_func_expr (expr : expr_a) (fromtype : perktype) : expr_a =
  match ( $ ) expr with
  | Var _ ->
      annot_copy expr (Cast ((fromtype, lambdatype_of_func fromtype), expr))
  | _ -> expr

(* and lambda_def_of_func_def_with_self (def : perkdef) (selftype : perktype) :
     perkdef =
   match def with
   | (typ, id), expr ->
       let new_typ = lambdatype_of_func typ in
       let new_expr = lambda_expr_of_func_expr_with_self expr typ selftype in
       ((new_typ, id), new_expr) *)

(** Transforms a function definition to a lambda definition *)
and lambda_def_of_func_def (def : perkdef) : perkdef =
  let (typ, id), expr = def in
  match ( $ ) expr with
  | Lambda _ ->
      let new_typ = lambdatype_of_func typ in
      ((new_typ, id), expr)
  | _ -> def

and lambda_def_of_func_def_ (def : perkdef) : perkdef =
  match def with
  | (typ, id), expr ->
      let new_typ = lambdatype_of_func typ in
      let new_expr = lambda_expr_of_func_expr expr typ in
      ((new_typ, id), new_expr)

(** Tranforms a function definition to a lambda definition *)
and lambda_of_func (func : perkfundef) : expr_t =
  let typ, _id, args, body = func in
  Lambda (typ, args, body, [], None)

(** Transform a variable or function definition to a declaration. *)
and decl_of_deforfun (def : deforfun_a) : perktype_attribute list * perkdecl =
  match ( $ ) def with
  (* If this def is a function, make its type a function type *)
  | DefFun (attr, (typ, id, params, _)) ->
      let new_typ = ([], Funtype (List.map fst params, typ), []) in
      (attr, (new_typ, id))
  (* If this def is a lambda, make its type a lambda type *)
  | DefVar (attr, ((typ, id), _)) ->
      (* let new_typ =
           match typ with
           | a, Funtype (params, ret), d -> (a, Lambdatype (params, ret, []), d)
           | _ -> typ
         in *)
      (attr, (typ, id))

(** Transform a variable or function declaration to a declaration. *)
and decl_of_declorfun (def : declorfun_a) : perkdecl =
  match ( $ ) def with
  (* If this def is a function, make its type a function type *)
  | DeclFun (typ, id) ->
      let new_typ =
        match typ with
        | a, Lambdatype (params, ret, free_vars), d ->
            if free_vars <> [] then
              raise_type_error def "function contains free vars"
                Function_contains_free_vars
            else (a, Funtype (params, ret), d)
        | _ -> typ
      in
      (new_typ, id)
  (* If this def is a lambda, make its type a lambda type *)
  | DeclVar (typ, id) ->
      (* let new_typ =
           match typ with
           | a, Funtype (params, ret), d -> (a, Lambdatype (params, ret, []), d)
           | _ -> typ
         in *)
      (typ, id)

(** Given a function definition, returns its function type. *)
and funtype_of_perkfundef (def : perkfundef) : perktype =
  let typ, _id, args, _body = def in
  ([], Funtype (List.map fst args, typ), [])

(** Given a list of annotated variable or function definitions, returns the
    identifiers of the defined functions *)
and get_member_functions (defs : deforfun_a list) : perkident list =
  List.filter
    (fun def ->
      match ( $ ) def with
      | DefFun (_, (_, _, _, _)) -> true
      | DefVar (_, ((_, _), _)) -> false)
    defs
  |> List.map (fun f ->
      match ( $ ) f with
      | DefFun (_, (_, id, _, _)) -> id
      | _ -> failwith "impossible: vars have been already filtered away")

and add_attrs_to_deforfun (attrs : perktype_attribute list) (def : deforfun_a) :
    deforfun_a =
  match ( $ ) def with
  | DefFun (old_attrs, (ret, id, params, body)) ->
      annot_copy def (DefFun (attrs @ old_attrs, (ret, id, params, body)))
  | DefVar (old_attrs, ((typ, id), expr)) ->
      annot_copy def (DefVar (attrs @ old_attrs, ((typ, id), expr)))

and add_lambda_name (e : expr_a) (name : perkident) : expr_a =
  match ( $ ) e with
  | Lambda (typ, params, body, free_vars, _) ->
      annot_copy e (Lambda (typ, params, body, free_vars, Some name))
  | _ -> e

(** creates a directory along with all the directories along a path *)
let rec mkdir_p path =
  if Sys.file_exists path then
    if Sys.is_directory path then ()
    else failwith (path ^ " exists but is not a directory")
  else
    let parent = Filename.dirname path in
    if parent <> path then mkdir_p parent;
    Sys.mkdir path 0o755

let create_file_with_dirs path =
  let dir = Filename.dirname path in
  mkdir_p dir;
  let oc = open_out path in
  (* write something if desired *)
  close_out oc

(** the directory to which the output will be saved *)
let target_dir_name = ref ""

let copy_file src dst =
  mkdir_p (Filename.dirname dst);
  (* Printf.printf "copying file %s %s\n" src dst; *)
  let buffer_size = 4096 in
  let buffer = Bytes.create buffer_size in
  let ic = open_in_bin src in
  let oc = open_out_bin dst in
  let rec loop () =
    match input ic buffer 0 buffer_size with
    | 0 -> ()
    | n ->
        output oc buffer 0 n;
        loop ()
  in
  loop ();
  close_in ic;
  close_out oc

(** copies all non source files to a target directory *)
let rec copy_non_perk_files src_dir dst_dir =
  let files = Sys.readdir src_dir in
  Array.iter
    (fun file ->
      let src_path = Filename.concat src_dir file in
      let dst_path = Filename.concat dst_dir file in
      (* Skip directories -- TODO: SKIPNT *)
      if not (Sys.is_directory src_path) then (
        if
          (* Skip .perk files *)
          not (Filename.check_suffix file ".perk")
        then copy_file src_path dst_path)
      else
        (* If directory, copy recursively *)
        copy_non_perk_files src_path dst_path)
    files

let () = Random.self_init ()

let random_string n =
  let chars =
    "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
  in
  let len = String.length chars in
  String.init n (fun _ -> chars.[Random.int len])

let execution_UUID = random_string 10
let is_C_file f = String.ends_with ~suffix:".h" f

let replace_if_end str old_sub new_sub =
  let old_len = String.length old_sub in
  let str_len = String.length str in
  if old_len > str_len then str
    (* old_sub is longer than str, no replacement possible *)
  else if String.sub str (str_len - old_len) old_len = old_sub then
    String.sub str 0 (str_len - old_len) ^ new_sub (* replace *)
  else str (* no replacement needed *)

(** Remove spurious type variable concretisations from the constructors *)
let subst_ctor_name (id : perkident) (placeholder : perktype)
    (_actual : perktype) : perkident =
  let pstr = "_perk_polym_" ^ !type_descriptor_of_perktype_ptr placeholder in
  (* let astr = "_perk_polym_" ^ !type_descriptor_of_perktype_ptr actual in *)
  let astr = "" in
  replace_if_end id pstr astr

let print_polyadt_instances
    (instances : (string, (perktype * bool) list) Hashtbl.t) : unit =
  if !verbose then (
    Printf.printf "PolyADT instances:\n";
    Hashtbl.iter
      (fun adt_name inst_list ->
        Printf.printf "ADT: %s\n" adt_name;
        List.iter
          (fun (typ, is_concrete) ->
            let typ_desc = !type_descriptor_of_perktype_ptr typ in
            Printf.printf "  Type: %s, Concrete: %b\n" typ_desc is_concrete)
          inst_list)
      instances;
    flush stdout)

let fresh_var_counter = ref 0

(** creates a new fresh variable __perk_s_n *)
let fresh_var (s : string) : string =
  let v = !fresh_var_counter in
  fresh_var_counter := v + 1;
  Printf.sprintf "__perk_%s_%d" s v
