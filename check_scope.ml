open Ast
open Environnement

(* On traite  la question 5 du  sujet qui est  de faire  une foncion  check_scope
    pour  une vérification  des portées.
   La structure de l'environnement et la recherche des noms sont dans
   environnement.ml *)

(*
La fonction  check_scope   prend  en  parametre  un  fichier
et verifie  les mauvaises utilisations

Pour  cela , nous  feraons  des d'autres fonction  que  check
scope  appelera en  fonction  du type  d'element  qur  lequel on
fait  la verification. Il y  aura  généralement , une  pour
les expressinos, une  pour  les  instructions, une  pour  les
declarations,  et une  pour  les  definitions.
*)

(*
    D'abord, celle  pour  les expressions qui prend en  parametre
    un environnement  et  une  expression et  renvoie un  booleen qui  indique  si  l'expression est correcte ou pas
*)

(* pour le Message d'erreur , on renvoie un booléen, et on affiche la
   cause sur la sortie d'erreur *)

(*  On recherche le propriétaire du bloc courant, c'est-à-dire le nom de la fonction ou de la procédure
   dans laquelle on se trouve. Les boucles et la base n'ont pas de propriétaire. *)
let rec bloc_courant = fun (env : environnement) ->
    match env with
    | [] -> " erreur : aucun bloc "
    | s :: reste -> if s.proprietaire <> "" then s.proprietaire else bloc_courant reste

(* on affiche l'erreur et on renvoie false *)
let erreur = fun env -> fun msg ->
    prerr_endline ("Erreur de portee (dans " ^ bloc_courant env ^ ") : " ^ msg);
    false

(* main.child2.x -> "main.child2.x" *)
let nom_en_texte = fun (id : quaIdentifiant) -> String.concat "." id

(** retourne true si le nom est déclaré dans l'environnement, false sinon. *)
let nom_declare = fun env -> fun id ->
    chercher_nom env id <> None
    || erreur env (nom_en_texte id ^ " n'est pas declare ou n'est pas visible ici")


(*on prend  exemple  sur  la  structure  d'une  expressiosn  définie  dans  ast.ml*)
let rec check_expression = fun env -> fun expr ->
    match expr with
    | Constante _ -> true
    | Ident id -> nom_declare env id
    | UnaOp (_, e) -> check_expression env e
    | BinOp (e1, _, e2) -> check_expression env e1 && check_expression env e2
    | CastorCall (id, args) ->
        nom_declare env id && List.for_all (check_expression env) args



(*au tour  de  check  instruction qui  prend en  parametre un  environnnement 
et  une  instruction .
comme  précedemment, il faut  prendre  en  compte tous  les constructeurs
qu'on  a  pu  définir  avant  dans  ast.ml ,  et adapter  la  fonction  en  conséquence.
*)

let rec check_instruction = fun env -> fun (_, instr) ->  (*ON laisse  les etiquettes et  on prend  la partie  core instruction *)
    match instr with
    | Null -> true
    | Affect (id, expr) -> nom_declare env id && check_expression env expr
    | ProcCall (id, args) -> nom_declare env id && List.for_all (check_expression env) args
    (* goto e : e doit être une étiquette (genre Etiquette).  *)
    | Goto id ->
        find_ligne env id = Some Etiquette  (*le  ou '||' permet de faire un OU logique , 
        soit  la premiere condition  est  vraie  et  on  ne passe  pas 
         à la secode,  soit  elle  est  fausse  et  on doit  alors  evaluer  
         la seconde partie  qui  est  icic  d'envoyer  une  erreur*)
        || erreur env ("goto " ^ id ^ " : aucune etiquette <<" ^ id ^ ">> dans ce sous-programme")
    | Exit (opt_id, opt_expr) ->
        (* exit maboucle : le nom doit désigner une boucle qui nous entoure (genre Boucle)*)
        (match opt_id with
        | Some id ->
            find_ligne env id = Some Boucle
            || erreur env ("exit " ^ id ^ " : aucune boucle de ce nom n'entoure cette instruction")
        | None -> true)
        && (match opt_expr with
            | Some expr -> check_expression env expr
            | None -> true)
    | Return opt_expr ->
        (match opt_expr with
        | Some expr -> check_expression env expr
        | None -> true)
    (*les boucles  ensuite*)
    | BSimple (nom, instrs) ->
        let env_corps = (match nom with
            | None -> env
            | Some n -> add_ligne (push_scope env "") (n, Boucle)) in
        List.for_all (check_instruction env_corps) instrs
    | BWhile (nom, expr, instrs) ->
        let env_corps = (match nom with
            | None -> env
            | Some n -> add_ligne (push_scope env "") (n, Boucle)) in
        check_expression env expr && List.for_all (check_instruction env_corps) instrs
    (* BFor of identifiant option * identifiant * fentete * bool * instruction list *)
    | BFor (nom, id, fentete, _, instrs) ->
        let env_corps = (match nom with
            | None -> env
            | Some n -> add_ligne (push_scope env "") (n, Boucle)) in
        (* Le for declare sa variable : on ne la cherche pas, on l'ajoute dans
           un nouveau niveau. Après la boucle, on continue avec env, où elle n'existe plus. *)
        let env_boucle = add_ligne (push_scope env_corps "") (id, Constant None) in
        (* Le domaine est vérifié dans env, à l'extérieur de la boucle *)
        let fentete_valid =
            match fentete with
            | FClassique (e1, e2) -> check_expression env e1 && check_expression env e2
            | FType (TypeIdent t) -> nom_declare env t
            | FType (TypeRange (t, e1, e2)) ->
                nom_declare env t && check_expression env e1 && check_expression env e2
        in
        fentete_valid && List.for_all (check_instruction env_boucle) instrs
    (* rappel : If of expression * instruction list * (expression * instruction list) list * instruction list*)
    | If (expr, then_instrs, elif_list, else_instrs) ->
        check_expression env expr
        && List.for_all (check_instruction env) then_instrs
        && List.for_all (fun (e, instrs) -> check_expression env e && List.for_all (check_instruction env) instrs) elif_list
        && List.for_all (check_instruction env) else_instrs
    (*rappel :  Case of expression * (choix list * instruction list) list*)
    | Case (expr, cases) ->
        check_expression env expr
        && List.for_all (fun (choix_list, instrs) ->
            List.for_all (fun choix ->
                match choix with
                | CUnique e -> check_expression env e
                | CRange (e1, e2) -> check_expression env e1 && check_expression env e2
                | COthers -> true
            ) choix_list
            && List.for_all (check_instruction env) instrs
        ) cases


(*
                type declaration =
    (* Une liste d'identifiants, un booléen pour savoir si c'est constant ou pas (true pour
       constant), un type optionnel, une expression (définition) optionnelle *)
    | DObjet of identifiant list * bool * type_ option * expression option
    (* Un identifiant, une expression, une expression *)
    | Dtype of identifiant * expression * expression
    (* Un identifiant, un type *)
    | DStype of identifiant * type_
    (* Une liste d'identifiants, un type, un identifiant qualifié *)
    | DRenommage of identifiant list * type_ * quaIdentifiant
    | DSpecification of specification
    | DDefinition of definition
and specification =
    | SProcedure of identifiant * parametre list
    | SFunction of identifiant * parametre list * quaIdentifiant
(* Comme précisé avant, on ne garde pas le nom deux fois : il n'y a donc pas le dernier
   identifiant, on garde juste le premier *)
and definition = specification * declaration list * instruction list
*)

(* une vérification sur  les types des paramètres , 
on  l'utilise  un peu  plus en bas*)
let params_valides = fun env -> fun (params : parametre list) ->
    List.for_all (fun (_, _, t) -> nom_declare env t) params

(* on  fait  une  boucle  sur  la  liste  des  paramètres 
et  on  ajoute  chaque  nom  dans  l'environnement *)
let ajouter_params = fun env -> fun (params : parametre list) ->
    List.fold_left
        (fun e (noms, mode, t) ->
            List.fold_left (fun e2 n -> add_ligne e2 (n, Parametre (mode, t))) e noms)
        env params

(* Toutes les étiquettes d'une liste d'instructions, y compris celles des
   instructions imbriquées (corps de boucle, branches de if et de case) :
   en Ada, elles appartiennent toutes au corps du sous-programme. *)
let rec etiquettes_de = fun (instrs : instruction list) ->
    List.concat_map
        (fun ((etqs, ci) : instruction) ->
            etqs @ (match ci with
                | BSimple (_, l) | BWhile (_, _, l) | BFor (_, _, _, _, l) -> etiquettes_de l
                | If (_, l1, elsifs, l2) ->
                    etiquettes_de l1
                    @ List.concat_map (fun (_, l) -> etiquettes_de l) elsifs
                    @ etiquettes_de l2
                | Case (_, alts) -> List.concat_map (fun (_, l) -> etiquettes_de l) alts
                | _ -> []))
        instrs

(* Vérifie qu'un type écrit dans le programme
   utilise un nom de type déclaré, et des bornes valides. *)
let check_type = fun env -> fun t ->
    match t with
    | TypeIdent q -> nom_declare env q
    | TypeRange (q, e1, e2) ->
        nom_declare env q && check_expression env e1 && check_expression env e2

(* Vérifie une déclaration et renvoie la paire (valide, nouvel environnement).
   *)
let rec check_declaration = fun env -> fun decl ->
    match decl with
    | DObjet (ids, is_const, type_opt, expr_opt) ->
        let type_valid = (match type_opt with
            | Some t -> check_type env t
            | None -> true) in
        let expr_valid = (match expr_opt with
            | Some e -> check_expression env e
            | None -> true) in
        (* X, Y :  quand on déclare plusieurs noms, on les ajoute un par un *)
        let genre = if is_const then Constant type_opt else Variable type_opt in
        let env2 = List.fold_left (fun e id -> add_ligne e (id, genre)) env ids in
        (type_valid && expr_valid, env2)
    | Dtype (id, e1, e2) ->
        (*on verifieles bornes, puis le tyoe est ajouté *)
        let bornes_valid = check_expression env e1 && check_expression env e2 in
        (bornes_valid, add_ligne env (id, Type (TypeIdent [id])))
    | DStype (id, t) ->
        (* subtype S is t : t doit exister, puis S est ajouté *)
        (check_type env t, add_ligne env (id, SousType t))
    | DRenommage (ids, t, cible) ->

        (* on cherche le nom de la cible dans l'environnement *)
        (match chercher_nom env cible with
         | Some genre ->
             let env2 = List.fold_left (fun e id -> add_ligne e (id, genre)) env ids in
             (check_type env t, env2)
         | None -> (erreur env ("renommage de " ^ nom_en_texte cible ^ " : ce nom n'est pas declare"), env))
    | DSpecification spec ->
        (* procedure P (...); : on vérifie les types et on ajoute P *)
        check_specification env spec
    | DDefinition def ->
        check_definition env def

(* on vérifie une spécification et on ajoute le nom du sous-programme dans env *)
and check_specification = fun env -> fun spec ->
    match spec with
    | SProcedure (nom, params) ->
        (params_valides env params, add_ligne env (nom, Procedure params))
    | SFunction (nom, params, retour) ->
        (params_valides env params && nom_declare env retour,
         add_ligne env (nom, Fonction (params, retour)))

(* Vérifie une définition de procédure ou de fonction.*)
and check_definition = fun env -> fun ((spec, decls, instrs) : definition) ->
    (* 1. le nom est ajouté dans le niveau EXTÉRIEUR : visible après la
          définition, et dans son propre corps (appels récursifs) *)
    let (spec_ok, env_ext) = check_specification env spec in
    (* 2. nouveau niveau pour le corps, avec les paramètres *)
    let params = (match spec with
        | SProcedure (_, p) -> p
        | SFunction (_, p, _) -> p) in
    let nom = (match spec with
        | SProcedure (n, _) -> n
        | SFunction (n, _, _) -> n) in
    (* le niveau du corps appartient au sous-programme  *)
    let env_corps = ajouter_params (push_scope env_ext nom) params in
    (* 3. les déclarations s'enchaînent et chacune voit les précédentes. *)
    let (decls_ok, env_decls) =
        List.fold_left
            (fun (ok, e) d ->
                let (ok_d, e2) = check_declaration e d in
                (ok && ok_d, e2))
            (true, env_corps) decls in
    (* 4. toutes les étiquettes du corps sont ajoutées avant de vérifier
          les instructions, car un goto peut viser une étiquette plus bas *)
    let env_final =
        List.fold_left (fun e l -> add_ligne e (l, Etiquette)) env_decls (etiquettes_de instrs) in
    (* 5. les instructions *)
    let instrs_ok = List.for_all (check_instruction env_final) instrs in
    (* on renvoie env_ext : le corps (paramètres, déclarations locales)
       disparaît, seul le nom du sous-programme reste visible *)
    (spec_ok && decls_ok && instrs_ok, env_ext)

(* le  point d'entrée (Q5) : un fichier est une définition, vérifiée à partir
   de l'environnement des prédéfinis. *)
let check_scope = fun (f : file) ->
    fst (check_definition envrmt f)
