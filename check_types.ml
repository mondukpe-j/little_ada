open Ast
open Environnement

(* Vérification des types (Q7).

   Nos choix :
   1. Pas de conversion implicite entre types nommés : avec X : Integer et
      A : Ascii, A := X est refusé. Seul un littéral entier (5) est
      compatible avec Integer ET avec tout type déclaré par type ... is range.
   2. Une constante sans type (C : constant := 1) prend le type de son
      expression ; pour un littéral entier, elle reste compatible comme lui.
   3. Une chaîne ("abc", constructeur Chaine de l'AST) n'est acceptée qu'en
      argument de put.
   4. Une conversion T(e) est permise entre types numériques (Integer,
      Float, types range) et refusée depuis ou vers Boolean.
   5. Opérateurs (règles d'Ada) :
        + - * /          même type numérique, résultat de ce type
        mod rem          même type entier
        **               numérique à gauche, Integer à droite
        = /= < > <= >=   même type, résultat Boolean
        and or xor and then or else, not   Boolean
        - abs (unaires)  numérique
   6. Avertissements (pas des erreurs) seulement quand tout est écrit en
      littéral : X : Integer range 0..10 := 20, et domaine vide 10..1.
   7. Les conditions sont Boolean ; return e a le type de retour de la
      fonction ; les arguments ont le type des paramètres ; les choix d'un
      case ont le type de l'expression testée.

   Comme dans check_modes, un nom introuvable n'est pas signalé ici
   (c'est le rôle de check_scope) : son type est "inconnu", et un type
   inconnu est accepté partout pour ne pas répéter l'erreur.
*)

(* Le type calculé d'une expression. Un type nommé est ramené à son type
   d'origine : un sous-type de Integer donne TNom "integer". *)
type type_calcule =
    | TNom of identifiant
    | TEntierLit            (* littéral entier : 5, -3, 2**7 *)
    | TChaine               (* littéral chaîne : "abc" *)
    | TInconnu              (* erreur déjà signalée, ou nom non déclaré *)

let erreur = fun msg ->
    prerr_endline ("Erreur de type : " ^ msg);
    false

let avertissement = fun msg -> prerr_endline ("Avertissement : " ^ msg)

let nom_en_texte = fun (id : quaIdentifiant) -> String.concat "." id

let texte_type = fun t ->
    match t with
    | TNom n -> n
    | TEntierLit -> "entier litteral"
    | TChaine -> "chaine"
    | TInconnu -> "inconnu"

(* Les familles de types *)
let est_type_entier = fun (n : identifiant) ->
    not (List.mem n ["float"; "boolean"; "character"])

let est_entier = fun t ->
    match t with
    | TNom n -> est_type_entier n
    | TEntierLit | TInconnu -> true
    | TChaine -> false

let est_numerique = fun t ->
    match t with
    | TNom n -> n = "float" || est_type_entier n
    | TEntierLit | TInconnu -> true
    | TChaine -> false

let est_booleen = fun t -> t = TNom "boolean" || t = TInconnu

(* Discret : utilisable dans un for ou un case (pas Float, pas chaîne) *)
let est_discret = fun t ->
    est_entier t || t = TNom "boolean" || t = TNom "character"

(* Le coeur de la question : quand deux types sont-ils compatibles ? *)
let compatible = fun t1 -> fun t2 ->
    match t1, t2 with
    | TInconnu, _ | _, TInconnu -> true
    | TChaine, _ | _, TChaine -> false
    | TEntierLit, TEntierLit -> true
    | TEntierLit, TNom n | TNom n, TEntierLit -> est_type_entier n
    | TNom a, TNom b -> a = b

(* Le type du résultat quand t1 et t2 sont compatibles : X + 1 a le type de X *)
let unifie = fun t1 -> fun t2 ->
    match t1 with
    | TEntierLit | TInconnu -> t2
    | _ -> t1

let nom_du_type = fun t ->
    match t with
    | TypeIdent q -> q
    | TypeRange (q, _, _) -> q

let dernier = fun (q : quaIdentifiant) -> List.nth q (List.length q - 1)

(* Le type d'origine d'un nom de type. Les sous-types sont enregistrés
   directement avec leur type d'origine (voir DStype), donc on remonte d'un
   seul cran ; le cas q2 = q est un sous-type qui cache son propre type
   d'origine (subtype integer is integer range ...). *)
let racine = fun env -> fun (q : quaIdentifiant) ->
    match chercher_nom env q with
    | None -> (true, TInconnu)
    | Some (Type t) -> (true, TNom (dernier (nom_du_type t)))
    | Some (SousType t) ->
        let q2 = nom_du_type t in
        if q2 = q then (true, TNom (dernier q))
        else (match chercher_nom env q2 with
              | Some (Type t2) -> (true, TNom (dernier (nom_du_type t2)))
              | _ -> (true, TNom (dernier q2)))
    | Some _ -> (erreur (nom_en_texte q ^ " n'est pas un type"), TInconnu)

let type_de_type = fun env -> fun t -> racine env (nom_du_type t)

(* ---------- Avertissements de domaine (choix 6) ---------- *)

(* Un littéral entier, éventuellement précédé d'un moins *)
let valeur_litterale = fun e ->
    match e with
    | Constante (Entier n) -> Some n
    | UnaOp (Neg, Constante (Entier n)) -> Some (-n)
    | _ -> None

(* Les bornes d'un type, quand il en a *)
let rec bornes_nom = fun env -> fun (q : quaIdentifiant) ->
    match chercher_nom env q with
    | Some (Type (TypeRange (_, a, b))) -> Some (a, b)
    | Some (SousType t) when nom_du_type t <> q -> bornes_type env t
    | Some (SousType (TypeRange (_, a, b))) -> Some (a, b)
    | _ -> None

and bornes_type = fun env -> fun t ->
    match t with
    | TypeRange (_, a, b) -> Some (a, b)
    | TypeIdent q -> bornes_nom env q

let verifier_ordre = fun a -> fun b ->
    match valeur_litterale a, valeur_litterale b with
    | Some va, Some vb when va > vb ->
        avertissement (Printf.sprintf "le domaine %d..%d est vide" va vb)
    | _ -> ()

let avertir_domaine = fun bornes -> fun e ->
    match bornes with
    | None -> ()
    | Some (a, b) ->
        (match valeur_litterale a, valeur_litterale b, valeur_litterale e with
         | Some va, Some vb, Some v when v < va || v > vb ->
             avertissement (Printf.sprintf "la valeur %d est hors du domaine %d..%d" v va vb)
         | _ -> ())

(* ---------- Expressions ---------- *)

let type_binop = fun op -> fun t1 -> fun t2 ->
    let operandes = texte_type t1 ^ " et " ^ texte_type t2 in
    match op with
    | Plus | Moins | Mult | Div ->
        if est_numerique t1 && est_numerique t2 && compatible t1 t2 then (true, unifie t1 t2)
        else (erreur ("+ - * / attendent deux nombres du meme type, pas " ^ operandes), TInconnu)
    | Mod | Rem ->
        if est_entier t1 && est_entier t2 && compatible t1 t2 then (true, unifie t1 t2)
        else (erreur ("mod et rem attendent deux entiers du meme type, pas " ^ operandes), TInconnu)
    | Puissance ->
        if est_numerique t1 && compatible (TNom "integer") t2 then (true, t1)
        else (erreur ("** attend un nombre a gauche et un Integer a droite, pas " ^ operandes), TInconnu)
    | Egal | Diff | Inf | Sup | InfEgal | SupEgal ->
        if compatible t1 t2 then (true, TNom "boolean")
        else (erreur ("comparaison entre types differents : " ^ operandes), TInconnu)
    | And | Or | Xor | AndThen | OrElse ->
        if est_booleen t1 && est_booleen t2 then (true, TNom "boolean")
        else (erreur ("and, or, xor attendent deux Boolean, pas " ^ operandes), TInconnu)

(* Renvoie (valide, type) : valide est faux si une erreur a été affichée *)
let rec type_de = fun env -> fun expr ->
    match expr with
    | Constante (Entier _) -> (true, TEntierLit)
    | Constante (Flottant _) -> (true, TNom "float")
    | Constante (Chaine _) -> (true, TChaine)
    | Ident id -> type_du_nom env id
    | UnaOp (op, e) ->
        let (ok, t) = type_de env e in
        (match op with
         | Neg | Abs ->
             if est_numerique t then (ok, t)
             else (erreur ("- et abs attendent un nombre, pas " ^ texte_type t), TInconnu)
         | Not ->
             if est_booleen t then (ok, TNom "boolean")
             else (erreur ("not attend un Boolean, pas " ^ texte_type t), TInconnu))
    | BinOp (e1, op, e2) ->
        let (ok1, t1) = type_de env e1 in
        let (ok2, t2) = type_de env e2 in
        let (ok3, t) = type_binop op t1 t2 in
        (ok1 && ok2 && ok3, t)
    | CastorCall (id, args) -> type_appel env id args

(* Le type de la valeur désignée par un nom *)
and type_du_nom = fun env -> fun id ->
    match chercher_nom env id with
    | None -> (true, TInconnu)
    | Some (Variable (Some t)) | Some (Constant (Some t)) -> type_de_type env t
    (* constante sans type déclarée avec un littéral entier (choix 2) *)
    | Some (Variable None) | Some (Constant None) -> (true, TEntierLit)
    | Some (Parametre (_, q)) -> racine env q
    | Some (Fonction ([], retour)) -> racine env retour      (* appel sans argument *)
    | Some (Fonction _) ->
        (erreur (nom_en_texte id ^ " est une fonction qui attend des arguments"), TInconnu)
    | Some (Type _) | Some (SousType _) ->
        (erreur (nom_en_texte id ^ " est un type, pas une valeur"), TInconnu)
    | Some _ -> (erreur (nom_en_texte id ^ " n'a pas de valeur"), TInconnu)

(* T(e) est une conversion si T est un type, sinon un appel de fonction *)
and type_appel = fun env -> fun id -> fun args ->
    match chercher_nom env id with
    | Some (Type _) | Some (SousType _) ->
        let (ok_cible, cible) = racine env id in
        (match args with
         | [arg] ->
             let (ok, t) = type_de env arg in
             if compatible cible t || (est_numerique cible && est_numerique t) then (ok_cible && ok, cible)
             else (erreur ("conversion impossible de " ^ texte_type t ^ " vers " ^ texte_type cible), TInconnu)
         | _ -> (erreur ("la conversion " ^ nom_en_texte id ^ "(...) prend un seul argument"), TInconnu))
    | Some (Fonction (params, retour)) ->
        let ok_args = check_arguments env id params args in
        let (ok_r, t) = racine env retour in
        (ok_args && ok_r, t)
    | Some (Procedure _) ->
        (erreur (nom_en_texte id ^ " est une procedure : elle ne renvoie pas de valeur"), TInconnu)
    | None -> (List.for_all (fun a -> fst (type_de env a)) args, TInconnu)
    | Some _ -> (erreur (nom_en_texte id ^ " n'est ni une fonction ni un type"), TInconnu)

(* L'expression e doit avoir le type attendu *)
and check_attendu = fun env -> fun attendu -> fun e ->
    let (ok, t) = type_de env e in
    ok && (compatible attendu t
           || erreur ("type attendu : " ^ texte_type attendu ^ ", type obtenu : " ^ texte_type t))

(* Chaque argument doit avoir le type du paramètre correspondant *)
and check_arguments = fun env -> fun id -> fun (params : parametre list) -> fun args ->
    let attendus = List.concat_map (fun (noms, _, q) -> List.map (fun _ -> q) noms) params in
    if List.length attendus <> List.length args then
        erreur (Printf.sprintf "%s attend %d argument(s), il en recoit %d"
                    (nom_en_texte id) (List.length attendus) (List.length args))
    else
        List.for_all2
            (fun q arg ->
                let (ok_q, t_param) = racine env q in
                ok_q && check_attendu env t_param arg)
            attendus args

let check_condition = fun env -> fun c ->
    let (ok, t) = type_de env c in
    ok && (est_booleen t
           || erreur ("une condition doit etre de type boolean, pas " ^ texte_type t))

(* Un type écrit dans une déclaration : son nom doit être un type, et les
   bornes d'un range doivent être du même type *)
let check_type = fun env -> fun t ->
    match t with
    | TypeIdent q -> fst (racine env q)
    | TypeRange (q, a, b) ->
        let (ok, base) = racine env q in
        let (ok_a, ta) = type_de env a in
        let (ok_b, tb) = type_de env b in
        verifier_ordre a b;
        ok && ok_a && ok_b
        && ((compatible base ta && compatible base tb)
            || erreur ("les bornes de " ^ nom_en_texte q ^ " range ... doivent etre de type " ^ texte_type base))

(* ---------- Instructions ---------- *)

(* Le genre d'une constante dont on ne connaît que le type calculé *)
let genre_constant = fun t ->
    match t with
    | TNom n -> Constant (Some (TypeIdent [n]))
    | _ -> Constant None

let est_put_ou_newline = fun (id : quaIdentifiant) -> id = ["put"] || id = ["newline"]

(* Les bornes du type déclaré d'un nom, pour les avertissements *)
let bornes_du_nom = fun env -> fun id ->
    match chercher_nom env id with
    | Some (Variable (Some t)) | Some (Constant (Some t)) -> bornes_type env t
    | Some (Parametre (_, q)) -> bornes_nom env q
    | _ -> None

let env_de_boucle = fun env -> fun (nom : identifiant option) ->
    match nom with
    | None -> env
    | Some n -> add_ligne (push_scope env "") (n, Boucle)

(* retour : le type de retour de la fonction en cours, None dans une procédure *)
let rec check_instruction = fun env -> fun retour -> fun (_, instr) ->
    match instr with
    | Null -> true
    | Goto _ -> true
    | Affect (id, e) ->
        let (ok, t_cible) = type_du_nom env id in
        avertir_domaine (bornes_du_nom env id) e;
        ok && check_attendu env t_cible e
    | ProcCall (id, args) ->
        (match chercher_nom env id with
         (* put et newline acceptent tout, y compris les chaînes (choix 3) *)
         | Some (Procedure []) when est_put_ou_newline id ->
             List.for_all (fun a -> fst (type_de env a)) args
         | Some (Procedure params) -> check_arguments env id params args
         | Some (Fonction _) ->
             erreur (nom_en_texte id ^ " est une fonction : sa valeur doit etre utilisee")
         | None -> List.for_all (fun a -> fst (type_de env a)) args
         | Some _ -> erreur (nom_en_texte id ^ " n'est pas une procedure"))
    | Exit (_, None) -> true
    | Exit (_, Some c) -> check_condition env c
    | Return None ->
        (match retour with
         | None -> true
         | Some _ -> erreur "return sans valeur dans une fonction")
    | Return (Some e) ->
        (match retour with
         | None -> erreur "une procedure ne renvoie pas de valeur"
         | Some t_retour -> check_attendu env t_retour e)
    | BSimple (nom, instrs) ->
        List.for_all (check_instruction (env_de_boucle env nom) retour) instrs
    | BWhile (nom, c, instrs) ->
        check_condition env c
        && List.for_all (check_instruction (env_de_boucle env nom) retour) instrs
    | BFor (nom, id, fentete, _, instrs) ->
        let (ok, t) = (match fentete with
            | FClassique (a, b) ->
                let (ok_a, ta) = type_de env a in
                let (ok_b, tb) = type_de env b in
                if compatible ta tb then (ok_a && ok_b, unifie ta tb)
                else (erreur ("bornes de boucle de types differents : " ^ texte_type ta ^ " et " ^ texte_type tb), TInconnu)
            | FType ty ->
                let ok_ty = check_type env ty in
                (ok_ty, if ok_ty then snd (type_de_type env ty) else TInconnu)) in
        (* for i in 1..10 : i est un Integer, comme en Ada *)
        let t = if t = TEntierLit then TNom "integer" else t in
        let ok_discret = est_discret t
            || erreur ("la variable d'une boucle for ne peut pas etre de type " ^ texte_type t) in
        let env_boucle = add_ligne (push_scope (env_de_boucle env nom) "") (id, genre_constant t) in
        ok && ok_discret && List.for_all (check_instruction env_boucle retour) instrs
    | If (c, then_instrs, elif_list, else_instrs) ->
        check_condition env c
        && List.for_all (check_instruction env retour) then_instrs
        && List.for_all (fun (c2, instrs) ->
               check_condition env c2 && List.for_all (check_instruction env retour) instrs) elif_list
        && List.for_all (check_instruction env retour) else_instrs
    | Case (e, cas) ->
        let (ok, t) = type_de env e in
        ok
        && (est_discret t || erreur ("case sur une expression de type " ^ texte_type t))
        && List.for_all (fun (choix_list, instrs) ->
            List.for_all (fun choix ->
                match choix with
                | CUnique c -> check_attendu env t c
                | CRange (a, b) -> check_attendu env t a && check_attendu env t b
                | COthers -> true
            ) choix_list
            && List.for_all (check_instruction env retour) instrs
        ) cas

(* ---------- Déclarations ---------- *)

let ajouter_noms = fun env -> fun ids -> fun genre ->
    List.fold_left (fun e id -> add_ligne e (id, genre)) env ids

let ajouter_params = fun env -> fun (params : parametre list) ->
    List.fold_left
        (fun e (noms, mode, t) -> ajouter_noms e noms (Parametre (mode, t)))
        env params

let ajouter_spec = fun env -> fun spec ->
    match spec with
    | SProcedure (nom, params) -> add_ligne env (nom, Procedure params)
    | SFunction (nom, params, retour) -> add_ligne env (nom, Fonction (params, retour))

(* Les types des paramètres et du retour doivent être des types *)
let check_spec = fun env -> fun spec ->
    let (params, retour) = (match spec with
        | SProcedure (_, p) -> (p, [])
        | SFunction (_, p, r) -> (p, [r])) in
    List.for_all (fun (_, _, q) -> fst (racine env q)) params
    && List.for_all (fun q -> fst (racine env q)) retour

let rec check_declaration = fun env -> fun decl ->
    match decl with
    | DObjet (ids, is_const, Some t, e_opt) ->
        let ok_t = check_type env t in
        (* si t n'est pas un type, l'erreur est déjà affichée : on ne la répète pas *)
        let attendu = if ok_t then snd (type_de_type env t) else TInconnu in
        let ok_e = (match e_opt with
            | None -> true
            | Some e -> avertir_domaine (bornes_type env t) e; check_attendu env attendu e) in
        let genre = if is_const then Constant (Some t) else Variable (Some t) in
        (ok_t && ok_e, ajouter_noms env ids genre)
    | DObjet (ids, _, None, Some e) ->
        (* C : constant := e; C prend le type de e (choix 2) *)
        let (ok, t) = type_de env e in
        let ok_chaine = t <> TChaine || erreur "une constante ne peut pas etre une chaine" in
        (ok && ok_chaine, ajouter_noms env ids (genre_constant t))
    | DObjet (_, _, None, None) -> (true, env)   (* refusé par le parser *)
    | Dtype (id, a, b) ->
        let (ok_a, ta) = type_de env a in
        let (ok_b, tb) = type_de env b in
        verifier_ordre a b;
        let ok_bornes = (est_entier ta && est_entier tb)
            || erreur ("les bornes du type " ^ id ^ " doivent etre entieres") in
        (* on garde les bornes, pour les avertissements de domaine *)
        (ok_a && ok_b && ok_bornes, add_ligne env (id, Type (TypeRange ([id], a, b))))
    | DStype (id, t) ->
        let ok_t = check_type env t in
        (* on enregistre S avec son type d'origine et ses bornes : un sous-type
           de sous-type est ainsi ramené directement au type d'origine *)
        (match (if ok_t then snd (type_de_type env t) else TInconnu) with
         | TNom n ->
             let t_origine = (match bornes_type env t with
                 | Some (a, b) -> TypeRange ([n], a, b)
                 | None -> TypeIdent [n]) in
             (ok_t, add_ligne env (id, SousType t_origine))
         | _ -> (ok_t, env))
    | DRenommage (ids, t, cible) ->
        (* r : T renames cible : cible doit être de type T *)
        let ok_t = check_type env t in
        (* si t n'est pas un type, l'erreur est déjà affichée : on ne la répète pas *)
        let attendu = if ok_t then snd (type_de_type env t) else TInconnu in
        let ok = check_attendu env attendu (Ident cible) in
        (match chercher_nom env cible with
         | Some genre -> (ok_t && ok, ajouter_noms env ids genre)
         | None -> (ok_t && ok, env))
    | DSpecification spec -> (check_spec env spec, ajouter_spec env spec)
    | DDefinition def -> check_definition env def

and check_definition = fun env -> fun ((spec, decls, instrs) : definition) ->
    let ok_spec = check_spec env spec in
    let env_ext = ajouter_spec env spec in
    let (nom, params, retour) = (match spec with
        | SProcedure (n, p) -> (n, p, None)
        | SFunction (n, p, r) -> (n, p, Some (snd (racine env r)))) in
    let env_corps = ajouter_params (push_scope env_ext nom) params in
    let (decls_valides, env_decls) =
        List.fold_left
            (fun (ok, e) d ->
                let (ok_d, e2) = check_declaration e d in
                (ok && ok_d, e2))
            (true, env_corps) decls in
    let instrs_valides = List.for_all (check_instruction env_decls retour) instrs in
    (ok_spec && decls_valides && instrs_valides, env_ext)

(* Point d'entrée (Q7) *)
let check_types = fun (f : file) ->
    fst (check_definition envrmt f)
