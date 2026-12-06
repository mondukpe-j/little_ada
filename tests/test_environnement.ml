(* Tests de l'environnement *)

(*
    L'idée ici, est de vérifier que la pile de l'environnement marche
    bien avant de s'en servir dans check_scope, check_modes et check_types.
    Pour ça, on reprend l'exemple Main / Child2 / Child2_1 du sujet :
    le nom x est déclaré à trois niveaux, et à chaque fois avec un genre
    différent. Comme ça, on sait tout de suite quel x on a trouvé.

    Pour lancer les tests, depuis la racine du projet :
      make test_env
*)

open Ast
open Environnement

let () =
  (* Dans Main, x est une variable de type integer *)
  let env = add_ligne envrmt ("x", Variable (Some (TypeIdent ["integer"]))) in
  (* On entre dans Child2, et là x est une constante *)
  let env = push_scope env "" in
  let env = add_ligne env ("x", Constant None) in
  (* On entre dans Child2_1, et là x est une étiquette *)
  let env = push_scope env "" in
  let env = add_ligne env ("x", Etiquette) in

  (* On doit tomber sur le x le plus haut dans la pile, celui de Child2_1 *)
  assert (find_ligne env "x" = Some Etiquette);
  (* y n'est déclaré nulle part, donc on ne doit pas le trouver *)
  assert (find_ligne env "y" = None);

  (* On sort de Child2_1 : on doit retrouver le x de Child2 *)
  let env = pop_scope env in
  assert (find_ligne env "x" = Some (Constant None));

  (* On sort de Child2 : on doit retrouver le x de Main *)
  let env = pop_scope env in
  assert (find_ligne env "x" = Some (Variable (Some (TypeIdent ["integer"]))));

  (* On enlève le dernier niveau, la pile est vide,
     donc dépiler encore une fois doit donner une erreur *)
  let env = pop_scope env in
  (match pop_scope env with
   | _ -> assert false
   | exception Failure _ -> ());

  print_endline "test_environnement : tous les tests passent"
