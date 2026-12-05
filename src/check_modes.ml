open Ast
open Environnement

(* ON traite  ici la question 4 : la  vérification des modes ).

    lire un nom demande le côté "in", l'écrire demande le
   côté "out" , on en deduit ce tableau

     mode du paramètre   lecture   écriture
     in (ou sans mode)     oui       non
     out                   non       oui
     in out                oui       oui

   Pour les autres noms : une variable se lit et s'écrit, une constante se
   lit seulement (cela couvre aussi true, false et la variable d'une boucle
   for, enregistrée comme Constant dans l'environnement).

   quelques choix  : 
   - passer un nom à un paramètre out ou in out revient à l'affecter :
     P(C) est refusé si C est une constante ou un paramètre in ;
   - un paramètre out ou in out doit recevoir un nom, pas une expression :
     P(x + 1) est refusé, car on ne sait pas dans quoi écrire.

   Le parcours de l'AST est le même que dans check_scope.ml (mêmes niveaux,
   mêmes noms ajoutés). Un nom introuvable n'est pas une erreur ici : c'est
   check_scope qui la signale, on ne la répète pas.
*)


let erreur = fun msg ->
    prerr_endline ("Erreur de mode : " ^ msg);
    false

let nom_en_texte = fun (id : quaIdentifiant) -> String.concat "." id

(* on verifie si l'on peut lire un nom. Seul un paramètre out seul l'interdit. *)
let check_lecture = fun env -> fun (id : quaIdentifiant) ->
    match chercher_nom env id with
    | Some (Parametre (Out, _)) ->
        erreur (nom_en_texte id ^ " est un parametre out : on ne peut pas le lire")
    | _ -> true

(* on verifie si l'on peut ecrire dans un nom, il faut une variable, ou un paramètre out
   ou in out. *)
let check_ecriture = fun env -> fun (id : quaIdentifiant) ->
    match chercher_nom env id with
    | None -> true                                   (* signalé par check_scope *)
    | Some (Variable _) -> true
    | Some (Parametre (Out, _)) | Some (Parametre (InOut, _)) -> true
    | Some (Parametre (In, _)) ->
        erreur (nom_en_texte id ^ " est un parametre in : on ne peut pas l'affecter")
    | Some (Constant _) ->
        erreur (nom_en_texte id ^ " est une constante : on ne peut pas l'affecter")
    | Some _ ->
        erreur (nom_en_texte id ^ " n'est pas une variable : on ne peut pas l'affecter")

(* on récupère  ici  la listes des modes qui  correspondent aux paramètres. *)
let modes_params = fun (params : parametre list) ->
    List.concat_map (fun (noms, m, _) -> List.map (fun _ -> m) noms) params


   (* on récupère les modes des éléments appelés du sous-programme appelé. *)
let modes_appel = fun env -> fun (id : quaIdentifiant) ->
    match chercher_nom env id with
    | Some (Procedure params) -> modes_params params
    | Some (Fonction (params, _)) -> modes_params params
    | _ -> []
(*ON fait  un peu comme  dans check_scope ,  il  y a  juste  les tests 
qu'on effectue qui  changent par rapport à check_scope. *)
let rec check_expression = fun env -> fun expr ->
    match expr with
    | Constante _ -> true
    | Ident id -> check_lecture env id
    | UnaOp (_, e) -> check_expression env e
    | BinOp (e1, _, e2) -> check_expression env e1 && check_expression env e2
    | CastorCall (id, args) -> check_arguments env (modes_appel env id) args

(* Chaque argument est vérifié selon le mode du paramètre qui lui correspond.*)
and check_arguments = fun env -> fun modes -> fun args ->
    match args, modes with
    | [], _ -> true
    | arg :: args_reste, [] ->
        check_expression env arg && check_arguments env [] args_reste
    | arg :: args_reste, m :: modes_reste ->
        let arg_valide = (match m, arg with
            | In, _ -> check_expression env arg
            | Out, Ident id -> check_ecriture env id
            | InOut, Ident id -> check_lecture env id && check_ecriture env id
            | _, _ ->
                erreur "un parametre out ou in out doit recevoir une variable, pas une expression") in
        arg_valide && check_arguments env modes_reste args_reste

let check_option = fun env -> fun (e_opt : expression option) ->
    match e_opt with
    | Some e -> check_expression env e
    | None -> true

(* Les bornes d'un type (Integer range a..b) sont des expressions lues *)
let check_type = fun env -> fun t ->
    match t with
    | TypeIdent _ -> true
    | TypeRange (_, e1, e2) -> check_expression env e1 && check_expression env e2

(* Comme dans check_scope : un nom de boucle optionnel ouvre un niveau *)
let env_de_boucle = fun env -> fun (nom : identifiant option) ->
    match nom with
    | None -> env
    | Some n -> add_ligne (push_scope env "") (n, Boucle)

let rec check_instruction = fun env -> fun (_, instr) ->  (* les étiquettes ne jouent aucun rôle ici *)
    match instr with
    | Null -> true
    | Goto _ -> true
    (* on  fait  des tests  aussi  bien sur  l'identifiant que sur l'expression *)
    | Affect (id, expr) -> check_ecriture env id && check_expression env expr
    | ProcCall (id, args) -> check_arguments env (modes_appel env id) args
    | Exit (_, cond) -> check_option env cond
    | Return e_opt -> check_option env e_opt
    (*les boucles, comme  dasn  check_scope , etant  donne que  les boucles 
        sont des scope  plus  locale à eux, on  cree un nouvel environnement pour chaque boucle 
        et on  l'utilise pour vérifier les instructions de la boucle *)
    | BSimple (nom, instrs) ->
        List.for_all (check_instruction (env_de_boucle env nom)) instrs
    | BWhile (nom, expr, instrs) ->
        check_expression env expr
        && List.for_all (check_instruction (env_de_boucle env nom)) instrs
    | BFor (nom, id, fentete, _, instrs) ->
        let fentete_valide = (match fentete with
            | FClassique (e1, e2) -> check_expression env e1 && check_expression env e2
            | FType t -> check_type env t) in
        (* la variable de boucle est en lecture seule : Constant *)
        let env_boucle = add_ligne (push_scope (env_de_boucle env nom) "") (id, Constant None) in
        fentete_valide && List.for_all (check_instruction env_boucle) instrs
    | If (expr, then_instrs, elif_list, else_instrs) ->
        check_expression env expr
        && List.for_all (check_instruction env) then_instrs
        && List.for_all (fun (e, instrs) ->
               check_expression env e && List.for_all (check_instruction env) instrs) elif_list
        && List.for_all (check_instruction env) else_instrs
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

        (*on ajoute les paramètres à l'environnement *)
let ajouter_params = fun env -> fun (params : parametre list) ->
    List.fold_left
        (fun e (noms, mode, t) ->
            List.fold_left (fun e2 n -> add_ligne e2 (n, Parametre (mode, t))) e noms)
        env params

(* on  check  maintenenant  les  déclarations  
on  s'adapte à chaque  constructeur de declaratino
*)
let rec check_declaration = fun env -> fun decl ->
    match decl with
    | DObjet (ids, is_const, type_opt, expr_opt) ->
        let type_valide = (match type_opt with
            | Some t -> check_type env t
            | None -> true) in
        let genre = if is_const then Constant type_opt else Variable type_opt in
        let env2 = List.fold_left (fun e id -> add_ligne e (id, genre)) env ids in
        (type_valide && check_option env expr_opt, env2)
    | Dtype (id, e1, e2) ->
        (check_expression env e1 && check_expression env e2,
         add_ligne env (id, Type (TypeIdent [id])))
    | DStype (id, t) -> (check_type env t, add_ligne env (id, SousType t))
    | DRenommage (ids, t, cible) ->
        (* renommer une constante donne une
           constante, que l'on ne pourra donc pas affecter*)
        (match chercher_nom env cible with
         | Some genre ->
             (check_type env t, List.fold_left (fun e id -> add_ligne e (id, genre)) env ids)
         | None -> (true, env))
    | DSpecification spec -> (true, ajouter_spec env spec)
    | DDefinition def -> check_definition env def

(*appelée au niveau  de  Dspecification , elle ajoute les spécifications au niveau de l'environnement *)
    and ajouter_spec = fun env -> fun spec ->
    match spec with
    | SProcedure (nom, params) -> add_ligne env (nom, Procedure params)
    | SFunction (nom, params, retour) -> add_ligne env (nom, Fonction (params, retour))

    (*liée a  check_declaration, elle verifie  le volet de verification  des definition *)
and check_definition = fun env -> fun ((spec, decls, instrs) : definition) ->
    let env_ext = ajouter_spec env spec in
    let (nom, params) = (match spec with
        | SProcedure (n, p) -> (n, p)
        | SFunction (n, p, _) -> (n, p)) in
    let env_corps = ajouter_params (push_scope env_ext nom) params in
    let (decls_valides, env_decls) =
        List.fold_left
            (fun (ok, e) d ->
                let (ok_d, e2) = check_declaration e d in
                (ok && ok_d, e2))
            (true, env_corps) decls in
    let instrs_valides = List.for_all (check_instruction env_decls) instrs in
    (decls_valides && instrs_valides, env_ext)

(* Point d'entrée pour  la verificaion des modes *)
let check_modes = fun (f : file) ->
    fst (check_definition envrmt f) (*on a  comme  retour une paire (valide, nouvel environnement) et  
    fst  permet  de  récupérer  le  premier  élément  de  la  paire ,  donc  le  résultat  de  la  vérification *)
