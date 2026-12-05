open Ast
open Environnement

(* Question 7 : vérification des types *)

(*
    L'idée ici, est de vérifier que les types sont respectés partout dans
    le programme : les affectations, les appels, les conditions, les
    return, etc.
    Pour ça, on calcule le type de chaque expression, et on regarde s'il
    est compatible avec le type attendu.
*)

(*
    Voici les choix qu'on a faits :

    1. Pas de conversion implicite. Si X est un Integer et A un Ascii,
       A := X est refusé. Par contre, un littéral entier comme 5 marche
       avec Integer et avec tous les types déclarés avec range.
    2. Une constante sans type (C : constant := 1) prend le type de son
       expression.
    3. Une chaîne ("abc") n'est acceptée que dans put.
    4. Une conversion T(e) marche entre nombres (Integer, Float, types
       range), mais pas avec Boolean.
    5. Pour les opérateurs, on suit les règles d'Ada :
         + - * /          deux nombres du même type
         mod rem          deux entiers du même type
         **               un nombre à gauche, un Integer à droite
         = /= < > <= >=   deux valeurs du même type, ça donne un Boolean
         and or xor not   des Boolean
         - abs            un nombre
    6. Les avertissements de domaine : on ne les donne que quand tout est
       écrit en dur, avec des nombres et des opérations
       (X : Integer range 0..10 := 20, C : Integer range 4..5 := 10 - 4,
       ou range 10..1). Ce ne sont pas des erreurs.
    7. Les conditions doivent être des Boolean, return doit renvoyer le
       bon type, les arguments doivent avoir le type des paramètres, et
       les choix d'un case le type de l'expression testée.

    Un nom qui n'est pas déclaré n'est pas signalé ici, c'est le travail
    de check_scope.  un  type  inconnu est  donné en cas de nom non déclaré.
*)

(*
    La verification  à faire  ici ,  est  un peu  pls  dense que les 
    cas précédents,,  donc  un plan du fihiet  est  donné  ici pour 
    mieux  s'y  retrouver

        Plan du fichier :
      1. Le type calculé et les fonctions d'affichage
      2. Les familles de types et la compatibilité
      3. Les avertissements de domaine
      4. Les expressions
      5. Les instructions
      6. Les déclarations, procédures et fonctions
      7. La fonction principale check_types
*)

(*
    1. Le type calculé et l'affichage
*)

(* Le type calculé d'une expression. Un type nommé est ramené à son type
   d'origine : un sous-type de Integer donne TNom "integer". *)
type type_calcule =
    | TNom of identifiant
    | TEntierLit            (* littéral entier : 5, -3, 2**7 *)
    | TChaine               (* littéral chaîne : "abc" *)
    | TInconnu              (* erreur déjà signalée, ou nom non déclaré *)

(* Affiche une erreur et renvoie false *)
let erreur = fun msg ->
    prerr_endline ("Erreur de type : " ^ msg);
    false

(* Affiche un avertissement, mais ne bloque rien *)
let avertissement = fun msg -> prerr_endline ("Avertissement : " ^ msg)

(* main.child2.x -> "main.child2.x", pour les messages *)
let nom_en_texte = fun (id : quaIdentifiant) -> String.concat "." id

(* Le nom d'un type calculé, pour les messages *)
let texte_type = fun t ->
    match t with
    | TNom n -> n
    | TEntierLit -> "entier litteral"
    | TChaine -> "chaine"
    | TInconnu -> "inconnu"

(*
    2. Les familles de types et la compatibilité
*)

(* Un type nommé est entier s'il n'est ni float, ni boolean, ni character.
   Ça couvre integer et tous les types "range" qu'on déclare *)
let est_type_entier = fun (n : identifiant) ->
    not (List.mem n ["float"; "boolean"; "character"])

(* on verifie si un type est entier (si inconnu, on dit oui pour ne pas répéter l'erreur) *)
let est_entier = fun t ->
    match t with
    | TNom n -> est_type_entier n
    | TEntierLit | TInconnu -> true
    | TChaine -> false

(* verifie si un type est un  nombre  ou  une  chaine ,  donc  on  s'attend à entier ou float *)
let est_numerique = fun t ->
    match t with
    | TNom n -> n = "float" || est_type_entier n
    | TEntierLit | TInconnu -> true
    | TChaine -> false

(* verifie si un type est un booléen *)
let est_booleen = fun t -> t = TNom "boolean" || t = TInconnu

(* Discret : utilisable dans un for ou un case (pas Float, pas chaîne) *)
let est_discret = fun t ->
    est_entier t || t = TNom "boolean" || t = TNom "character"

(* on verifie  la compatibilite entre deux types *)
let compatible = fun t1 -> fun t2 ->
    match t1, t2 with
    | TInconnu, _ | _, TInconnu -> true
    | TChaine, _ | _, TChaine -> false
    | TEntierLit, TEntierLit -> true (*literal entier*)
    | TEntierLit, TNom n | TNom n, TEntierLit -> est_type_entier n
    | TNom a, TNom b -> a = b

(* le type du résultat quand t1 et t2 sont compatibles : X + 1 a le type de X *)
let unifie = fun t1 -> fun t2 ->
    match t1 with
    | TEntierLit | TInconnu -> t2
    | _ -> t1

(* le nom écrit dans un type, par exmple  integer Integer range 0..10 donne integer *)
let nom_du_type = fun t ->
    match t with
    | TypeIdent q -> q
    | TypeRange (q, _, _) -> q

(* retrouver  le dernier morceau d'un nom qualifié : main.ascii donne ascii *)
let dernier = fun (q : quaIdentifiant) -> List.nth q (List.length q - 1)

(* Le type d'origine d'un nom de type. Les sous-types sont enregistrés
   directement avec leur type d'origine (voir DStype), donc on remonte d'un
   seul cran*)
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

(* la meme chose que racine, mais à partir d'un type de l'AST *)
let type_de_type = fun env -> fun t -> racine env (nom_du_type t)

(*
    3. Les avertissements de domaine
*)

(* a ** b pour des entiers, avec b >= 0 *)
let rec puissance = fun a -> fun b ->
    if b = 0 then 1 else a * puissance a (b - 1)

(* 
fonction qui  a ete  modifiée  suite un a  test , le range.ADA , 
on  ne calculait  pas  les expressions faites   de  literraux  donc  corrigé
maintenant : La valeur d'une expression écrite seulement avec des nombres entiers
   et des opérations : 10 - 4 donne Some 6, 2 ** 7 donne Some 128.
   Dès qu'il y a un nom, un appel ou une division par 0, on ne sait pas
   calculer : None, et on ne dira rien. *)
let rec valeur_litterale = fun e ->
    match e with
    | Constante (Entier n) -> Some n
    | UnaOp (Neg, e1) -> Option.map (fun v -> - v) (valeur_litterale e1)
    | UnaOp (Abs, e1) -> Option.map abs (valeur_litterale e1)
    | BinOp (e1, op, e2) ->
        (match valeur_litterale e1, valeur_litterale e2 with
         | Some a, Some b ->
             (match op with
              | Plus -> Some (a + b)
              | Moins -> Some (a - b)
              | Mult -> Some (a * b)
              | Div when b <> 0 -> Some (a / b)
              (* rem garde le signe de a, comme le mod d'OCaml *)
              | Rem when b <> 0 -> Some (a mod b)
              (* mod d'Ada : le résultat a le signe de b *)
              | Mod when b <> 0 ->
                  let r = a mod b in
                  if r <> 0 && (r < 0) <> (b < 0) then Some (r + b) else Some r
              | Puissance when b >= 0 -> Some (puissance a b)
              | _ -> None)
         | _ -> None)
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

(* range 10..1 : domaine vide -> avertissement *)
let verifier_ordre = fun a -> fun b ->
    match valeur_litterale a, valeur_litterale b with
    | Some va, Some vb when va > vb ->
        avertissement (Printf.sprintf "le domaine %d..%d est vide" va vb)
    | _ -> ()

(* X : Integer range 0..10 := 20 : valeur hors du domaine -> avertissement *)
let avertir_domaine = fun bornes -> fun e ->
    match bornes with
    | None -> ()
    | Some (a, b) ->
        (match valeur_litterale a, valeur_litterale b, valeur_litterale e with
         | Some va, Some vb, Some v when v < va || v > vb ->
             avertissement (Printf.sprintf "la valeur %d est hors du domaine %d..%d" v va vb)
         | _ -> ())

(*
toujours un  complement  par rapport  à  rang.ada  qui  n'avait pas passsé
A := B : on ne connaît pas la valeur de B, mais on connaît son domaine.
   Si les deux domaines n'ont aucune valeur en commun, l'affectation
   échouera forcément à l'exécution -> avertissement *)
let avertir_domaines = fun bornes_cible -> fun bornes_source -> fun (nom : quaIdentifiant) ->
    match bornes_cible, bornes_source with
    | Some (a, b), Some (c, d) ->
        (match valeur_litterale a, valeur_litterale b, valeur_litterale c, valeur_litterale d with
         | Some bas_a, Some haut_a, Some bas_b, Some haut_b
           when haut_b < bas_a || bas_b > haut_a ->
             avertissement (Printf.sprintf
                 "aucune valeur de %s (%d..%d) ne rentre dans le domaine %d..%d"
                 (nom_en_texte nom) bas_b haut_b bas_a haut_a)
         | _ -> ())
    | _ -> ()

(*
    4. Les expressions
    Chaque fonction renvoie une paire (valide, type).
*)

(* Le type du résultat d'une opération binaire *)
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

(* Le type d'une expression. Renvoie (valide, type) : valide est faux si
   une erreur a été affichée *)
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
    (* constante sans type déclarée avec un littéral entier *)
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

(* Une condition (if, while, exit when) doit être un booléen *)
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

(*
     5. Les instructions
*)

(* Le genre d'une constante dont on ne connaît que le type calculé *)
let genre_constant = fun t ->
    match t with
    | TNom n -> Constant (Some (TypeIdent [n]))
    | _ -> Constant None

(* Les procédures prédéfinies qui acceptent n'importe quels arguments *)
(* ajout  de new_line  et  put_line ,  apres  test 
je suppose  que c'était  aussi une malconmprehension  , et  qu'on  devrait 
juste  avoir  ce deux  là , au  lieu  de  new  et  putline,  à confirmer*)
let est_put_ou_newline = fun (id : quaIdentifiant) -> List.mem id [["put"]; ["newline"]; ["new_line"]; ["put_line"]]

(* Les bornes du type déclaré d'un nom, pour les avertissements *)
let bornes_du_nom = fun env -> fun id ->
    match chercher_nom env id with
    | Some (Variable (Some t)) | Some (Constant (Some t)) -> bornes_type env t
    | Some (Parametre (_, q)) -> bornes_nom env q
    | _ -> None

(* Les deux avertissements possibles quand on met e dans une variable :
   une valeur calculable (X := 20), ou un nom avec son domaine (X := Y) *)
let avertir_affectation = fun env -> fun bornes_cible -> fun e ->
    avertir_domaine bornes_cible e;
    match e with
    | Ident y -> avertir_domaines bornes_cible (bornes_du_nom env y) y
    | _ -> ()

(* Comme dans check_scope : une boucle nommée ouvre un niveau avec son nom *)
let env_de_boucle = fun env -> fun (nom : identifiant option) ->
    match nom with
    | None -> env
    | Some n -> add_ligne (push_scope env "") (n, Boucle)

(* ----un epu  longue, surtout  avec les  differents  choix  de constructeurs
retour : le type de retour de la fonction en cours, None dans une procédure *)
let rec check_instruction = fun env -> fun retour -> fun (_, instr) ->
    match instr with
    | Null -> true
    | Goto _ -> true
    (* x := e : e doit avoir le type de x *)
    | Affect (id, e) ->
        let (ok, t_cible) = type_du_nom env id in
        avertir_affectation env (bornes_du_nom env id) e;
        ok && check_attendu env t_cible e
    (* appel de procédure : les arguments doivent avoir le type des paramètres *)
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
    (* return : on compare avec le type de retour de la fonction *)
    | Return None ->
        (match retour with
         | None -> true
         | Some _ -> erreur "return sans valeur dans une fonction")
    | Return (Some e) ->
        (match retour with
         | None -> erreur "une procedure ne renvoie pas de valeur"
         | Some t_retour -> check_attendu env t_retour e)
    (* les boucles : la condition doit être booléenne, puis on vérifie le corps *)
    | BSimple (nom, instrs) ->
        List.for_all (check_instruction (env_de_boucle env nom) retour) instrs
    | BWhile (nom, c, instrs) ->
        check_condition env c
        && List.for_all (check_instruction (env_de_boucle env nom) retour) instrs
    (* for : on trouve le type de la variable avec l'en-tête, puis on
       l'ajoute comme constante pour le corps *)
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
    (* if : toutes les conditions (if et elsif) doivent être booléennes *)
    | If (c, then_instrs, elif_list, else_instrs) ->
        check_condition env c
        && List.for_all (check_instruction env retour) then_instrs
        && List.for_all (fun (c2, instrs) ->
               check_condition env c2 && List.for_all (check_instruction env retour) instrs) elif_list
        && List.for_all (check_instruction env retour) else_instrs
    (* case : chaque choix doit avoir le type de l'expression testée *)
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

(*
    6. Les déclarations, procédures et fonctions
    Comme dans check_scope : on renvoie (valide, nouvel environnement).
*)

(* Ajoute plusieurs noms avec le même genre (X, Y : Integer) *)
let ajouter_noms = fun env -> fun ids -> fun genre ->
    List.fold_left (fun e id -> add_ligne e (id, genre)) env ids

(* Ajoute les paramètres d'un sous-programme dans son niveau *)
let ajouter_params = fun env -> fun (params : parametre list) ->
    List.fold_left
        (fun e (noms, mode, t) -> ajouter_noms e noms (Parametre (mode, t)))
        env params

(* Ajoute le nom de la procédure ou de la fonction *)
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


(* un  peu  long  egalement ,  meme  parcout  comme  dasn les 
autres  scopes,   les tests  qui  changent  de  contexte *)
let rec check_declaration = fun env -> fun decl ->
    match decl with
    (* X : T := e; la valeur e doit avoir le type T *)
    | DObjet (ids, is_const, Some t, e_opt) ->
        let ok_t = check_type env t in
        (* si t n'est pas un type, l'erreur est déjà affichée : on ne la répète pas *)
        let attendu = if ok_t then snd (type_de_type env t) else TInconnu in
        let ok_e = (match e_opt with
            | None -> true
            | Some e -> avertir_affectation env (bornes_type env t) e; check_attendu env attendu e) in
        let genre = if is_const then Constant (Some t) else Variable (Some t) in
        (ok_t && ok_e, ajouter_noms env ids genre)
    | DObjet (ids, _, None, Some e) ->
        (* C : constant := e; C prend le type de e (choix 2) *)
        let (ok, t) = type_de env e in
        let ok_chaine = t <> TChaine || erreur "une constante ne peut pas etre une chaine" in
        (ok && ok_chaine, ajouter_noms env ids (genre_constant t))
    | DObjet (_, _, None, None) -> (true, env)   (* refusé par le parser *)
    (* type T is range a..b : les bornes doivent être entières *)
    | Dtype (id, a, b) ->
        let (ok_a, ta) = type_de env a in
        let (ok_b, tb) = type_de env b in
        verifier_ordre a b;
        let ok_bornes = (est_entier ta && est_entier tb)
            || erreur ("les bornes du type " ^ id ^ " doivent etre entieres") in
        (* on garde les bornes, pour les avertissements de domaine *)
        (ok_a && ok_b && ok_bornes, add_ligne env (id, Type (TypeRange ([id], a, b))))
    (* subtype S is t *)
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

(* Une procédure ou une fonction, en 4 étapes comme dans check_scope *)
and check_definition = fun env -> fun ((spec, decls, instrs) : definition) ->
    (* 1. on vérifie l'en-tête et on ajoute le nom dehors *)
    let ok_spec = check_spec env spec in
    let env_ext = ajouter_spec env spec in
    (* pour une fonction, on garde son type de retour pour les return *)
    let (nom, params, retour) = (match spec with
        | SProcedure (n, p) -> (n, p, None)
        | SFunction (n, p, r) -> (n, p, Some (snd (racine env r)))) in
    (* 2. un nouveau niveau avec les paramètres *)
    let env_corps = ajouter_params (push_scope env_ext nom) params in
    (* 3. les déclarations, une par une *)
    let (decls_valides, env_decls) =
        List.fold_left
            (fun (ok, e) d ->
                let (ok_d, e2) = check_declaration e d in
                (ok && ok_d, e2))
            (true, env_corps) decls in
    (* 4. les instructions *)
    let instrs_valides = List.for_all (check_instruction env_decls retour) instrs in
    (ok_spec && decls_valides && instrs_valides, env_ext)

(*
    7. La fonction principale
    fst garde seulement le booléen de la paire (valide, environnement)
*)
let check_types = fun (f : file) ->
    fst (check_definition envrmt f)
