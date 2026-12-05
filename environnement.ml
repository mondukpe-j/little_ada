open Ast

(*
  L'idée  ici, est de definir  un  environnment  approprié
  afin  de pourquoi  répertorier les identifiants,  types ,  et  
  tout  ce qu'il  nous  arrive  d'utiliser  dans  le  programme..
  Pour  cela, on a  pensé  a utiliser  une pile . Cela  
  permet  non seulement , de répertorier  les  identifiants, 
  mais aussi de  gérer  les  portées, et  de  gérer  les  variables
    locales,  et  globales.
*)
(*
    Ce fichier est fait  pour  designer une structure qui
    sera commune  à checktypes,  check_modes , et  check_scope

    check_scope  pour  verifier si  un  nom  existe  dans  l'environnement
    check_types pour  verifier  le type
    check_modes pour  verifier  par  exemple  s'il  s'agit  d'une  constante,
    ou s'il  s'agit d'un paramètre  in  ou out 
*)


(*
  On  va commencer  par faire un type  genre  pour  tous
  les genres d'objets qu'on peut  avoir  dans le sujet
*)

type genre =
    | Variable of type_ option
    | Constant of type_ option   (*Diiferent  de  'Constante' pour  qu'il  n'y  ait pas  d'ambiguite*)
    | Type of  type_
    (* les sous-programmes gardent leurs paramètres : check_modes en a besoin
       pour savoir si un argument est passé à un paramètre out *)
    | Fonction of parametre list * quaIdentifiant
    | Procedure of parametre list
    | Parametre of mode * quaIdentifiant
    (* subtype S is t : on garde t, check_types en a besoin pour savoir de
       quel type S est issu (et avec quelles bornes) *)
    | SousType of type_
    | Etiquette
    | Boucle
    


(*
    Pour  un renommage ,  il  est  plus  interessant 
    d'enregister  un  nouveau  nom  mais  avec le genre
    de l'ancien  nom.  Donc on  cherche ce que l'ancien  nom était, 
    et on  enregistre  le  nouveau  nom avec le genre de l'ancien 
*)


(*
    Comme précisé une peu  plus  haut, on  utilisera une pile 
    pour la gestion de l'environnement. Etant  donné qu'il  y  a
    des  variables locales, et  globales,  il faudrait  trouver
    un moyen de  gérer  les  portées.  Pour  cela, on peut  penser  à une 
    sorte  de liste de liste en plus  de la grande pile de 
    l'environnement. On sauvegarde  la  pile  de l'environnement  
    à chaque fois qu'on  entre dans une nouvelle portée, et on  la 
    restaure  à chaque fois qu'on sort de cette portée.
*)

(* Un niveau (scope) : les noms déclarés dans un bloc, et le nom de la
   procédure ou fonction à laquelle ce bloc appartient (son propriétaire).
   Le propriétaire sert pour  les  noms qualifiés ..  par  exemple  Main.Child2.X désigne le x du
   niveau dont le propriétaire est child2, lui-même qui a  pour  propriétaire  main.
   Les scope des boucles et le niveau de base ont un propriétaire vide
   (""), ce qui permet de les distinguer des scopes de sous-programmes.
   Le niveau de base contient les prédéfinis. *)
type scope = {
    proprietaire : identifiant;
    entrees : (identifiant * genre) list;
}

type environnement = scope list



(* Empile un niveau vide appartenant à proprietaire *)
let push_scope = fun env -> fun proprietaire ->
    { proprietaire = proprietaire; entrees = [] } :: env

(* ici ,  on  depile un niveau *)
let pop_scope = fun env ->
    match env with
    | [] -> failwith "l'environnement est vide"
    | _ :: scope_inf -> scope_inf

(*on  ajoute un  nouvele  element  au scope  tout  en  haut  de  
le  pile *)
let  add_ligne = fun env -> fun (id, genre) ->
    match env with
    | [] -> failwith "l'environnement est vide"
    | scope_sup :: scope_inf ->
        let nv_entree = (id, genre) :: scope_sup.entrees in  (*de  nouvelles  donnees  dans  le scope  en  faut  de la pile, on garde  le eme  proprietaire*)
        { scope_sup with entrees = nv_entree } :: scope_inf


(*
    Il s'agit  ici d'une fonction pour  retrouver un identifiant 
    dans l'environnement. On commence par cherche  dans  le scope 
    le plus en haut de la pile et  si on ne le trouve pas, on  continue  
    à chercher dans  les scopes inférieurs.  Si on ne le trouve pas, 
    on  retourne None
*)

let rec find_ligne = fun env -> fun id ->
    match env with
    | [] -> None
    | scope :: scope_inf ->
        match List.assoc_opt id scope.entrees with (* List.assoc_opt id  scope  permet de chercher un élément dans une liste *)
        | Some genre -> Some genre
        | None -> find_ligne scope_inf id

(*
    Définissons  notre environnement de base ,  avec les prédéfinis
    prévus . 
    Les types integer, boolean et float, les constantes true et false ainsi que les
    procédures Put et NewLine (qui prennent un nombre variable d’argument) seront
    considérées comme prédéfinies et ne poseront donc pas de problème de portée.
    Les types Integer, Float, Boolean et Character sont prédéfinis.
*)

let envrmt : environnement = 
    let base = [
        ("integer", Type (TypeIdent ["integer"]));
        ("float", Type (TypeIdent ["float"]));
        ("boolean", Type (TypeIdent ["boolean"]));
        ("character", Type (TypeIdent ["character"]));
        ("true", Constant (Some (TypeIdent ["boolean"])));
        ("false", Constant (Some (TypeIdent ["boolean"])));
        (* put et newline acceptent n'importe quels arguments : on les déclare
           sans paramètre, et un argument en trop est considéré comme lu (in) *)
        ("put", Procedure []);
        ("newline", Procedure []);
        (* ajoutés  suite  à des  erruers lors des tests  des exmples  proposés qui utilisent New_Line et Put_Line *)
        ("new_line", Procedure []);
        ("put_line", Procedure []);
    ] in
    [{ proprietaire = ""; entrees = base }]  (* On met le scope de base dans une liste pour créer l'environnement initial *)


(*  ici,  on  verifie si  le  nom  qualifié  appartient  à l'environnement, donc
    on  utilise  un nom qualifie  dans  le sens inverse
    donc Vrai si les niveaux en haut de env appartiennent, du haut vers le bas,
   aux noms de prefixe_inv (le préfixe qualifié lu à l'envers). *)
let rec chaine_correspond = fun env -> fun prefixe_inv ->
    match prefixe_inv, env with
    | [], _ -> true
    | p :: ps, s :: reste -> s.proprietaire = p && chaine_correspond reste ps
    | _ :: _, [] -> false

(*  On recherche ici,  un nom  qualifié  juste dans  le scope le plus  en  faut
    .la fonction etant récursive, on  peut  chercher ensuite si  necessaire dans les scopes
inférieurs.  On  ne cherche pas dans les scopes inférieurs si le préfixe ne correspond pas à la 
chaîne de propriétaires.*)
let rec chercher_qualifie = fun env -> fun prefixe_inv -> fun x ->
    match env with
    | [] -> None
    | s :: reste ->
        if chaine_correspond env prefixe_inv then List.assoc_opt x s.entrees
        else chercher_qualifie reste prefixe_inv x

(*  On cherche ici,  le genre d'un nom qualifié ou non.  On  
    commence par chercher le nom simple dans le scope le plus en haut 
    de la pile. Si on ne le trouve pas, on continue à chercher dans 
    les scopes inférieurs. Si on ne le trouve pas, on retourne None. *)

let chercher_nom = fun env -> fun (id : quaIdentifiant) ->
    match List.rev id with
    | [] -> None
    | [x] -> find_ligne env x                                  (* nom simple *)
    | x :: prefixe_inv -> chercher_qualifie env prefixe_inv x  (* a.b.x *)
