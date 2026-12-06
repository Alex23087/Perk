open Ast

(* open Pirc *)
open Type_symbol_table

type type_record = {
  typedesc : string;
  ptype : perktype;
  dependencies : perkident list;
}
[@@deriving show]

let generate_types () : type_record list =
  let out : type_record list ref = ref [] in
  (* Filter the type symbol table to get the types that need generation *)
  let type_generation_list : type_record list ref =
    ref
      (Hashtbl.fold
         (fun k ((typ, code), from) acc ->
           if is_builtin_type k (typ, code) then (
             Utils.say_here
               (Printf.sprintf
                  "Skipping type generation for %s because it's a builtin type"
                  k);
             acc)
           else if from <> !Utils.fnm then (
             Utils.say_here
               (Printf.sprintf
                  "Skipping type generation for %s because it's defined in a \
                   different file: %s"
                  k from);
             acc)
           else (
             Utils.say_here
               (Printf.sprintf
                  "Adding type generation %s file = %s defined in %s" k
                  !Utils.fnm from);
             {
               typedesc = k;
               ptype = typ;
               dependencies = dependencies_of_type typ;
             }
             :: acc))
         type_symbol_table [])
  in

  let sort_based_on_deps_count t1 t2 =
    compare (List.length t1.dependencies) (List.length t2.dependencies)
  in
  type_generation_list :=
    List.sort sort_based_on_deps_count !type_generation_list;
  List.iter
    (fun (typ : type_record) ->
      Utils.say_here
        (Printf.sprintf "Type: %s, Dependencies: [%s]" typ.typedesc
           (String.concat ", " typ.dependencies)))
    !type_generation_list;
  while List.length !type_generation_list > 0 do
    (* say_here "generate_types"; *)
    let typerec = List.hd !type_generation_list in
    if List.length typerec.dependencies > 0 then
      Utils.say_here
        (Printf.sprintf "Warning: Type %s depends on %s, not yet generated"
           (List.hd
              (List.map
                 (fun (tr : type_record) -> tr.typedesc)
                 !type_generation_list))
           (List.hd
              (List.map
                 (fun (tr : type_record) -> String.concat ", " tr.dependencies)
                 !type_generation_list)));

    out := !out @ [ typerec ];
    type_generation_list := List.tl !type_generation_list;
    (* Remove dependency from other elements *)
    type_generation_list :=
      List.sort sort_based_on_deps_count
        (List.map
           (fun (tr : type_record) : type_record ->
             {
               typedesc = tr.typedesc;
               ptype = tr.ptype;
               dependencies =
                 List.filter (fun id -> id <> typerec.typedesc) tr.dependencies;
             })
           !type_generation_list)
  done;
  !out
