(*
    Tests du module Environnement.
    Scénario : l'exemple Main / Child2 / Child2_1 du sujet (Q5),
    où le nom x est déclaré à trois niveaux différents.

    Compilation et exécution :
      ocamlc ast.ml environnement.ml test_environnement.ml -o test_env
      ./test_env
*)

open Ast
open Environnement

let () =
  (* Niveau de Main : x est une variable *)
  let env = add_ligne envrmt ("x", Variable (Some (TypeIdent ["integer"]))) in
  (* On entre dans Child2 : x est une constante *)
  let env = push_scope env "" in
  let env = add_ligne env ("x", Constant None) in
  (* On entre dans Child2_1 : x est une étiquette *)
  let env = push_scope env "" in
  let env = add_ligne env ("x", Etiquette) in

  (* Point 3 : on doit trouver le x du dessus (Child2_1) *)
  assert (find_ligne env "x" = Some Etiquette);
  (* Un nom jamais déclaré n'est trouvé à aucun niveau *)
  assert (find_ligne env "y" = None);

  (* On sort de Child2_1 : on retrouve le x de Child2 *)
  let env = pop_scope env in
  assert (find_ligne env "x" = Some (Constant None));

  (* On sort de Child2 : on retrouve le x de Main *)
  let env = pop_scope env in
  assert (find_ligne env "x" = Some (Variable (Some (TypeIdent ["integer"]))));

  (* Dépiler le dernier niveau puis encore une fois doit échouer *)
  let env = pop_scope env in
  (match pop_scope env with
   | _ -> assert false
   | exception Failure _ -> ());

  print_endline "test_environnement : tous les tests passent"
