(* Question 1 : définition *)

(*
    D'après la description du sujet, l'AST garde la structure, les valeurs et les noms
    normalisés (tout en minuscules peut-être, puisque la casse n'est pas importante).
    On n'a pas besoin des éléments qui sont principalement là pour la lecture du texte,
    comme les parenthèses, les points-virgules, les underscores ou la casse.
*)

(*
    Comme il y a des choses qu'on n'a pas besoin de garder dans l'AST, on les oublie et on
    ne garde que les éléments qui sont nécessaires aux analyses. Ainsi, un identifiant
    est une chaîne de caractères normalisée (tout en minuscules). Un identifiant qualifié
    est une liste d'identifiants.
*)

type identifiant = string
type quaIdentifiant = identifiant list

(*
    Si on part du principe qu'on ne laisse pas les symboles possibles au niveau des
    constantes et qu'on les calcule directement, on arrive à trois types principaux pour
    les constantes : int, float et string. On retient donc le constructeur.

    Le type entier est utilisé seulement quand il n'y a ni point ni exposant négatif,
    sinon c'est un flottant.
*)

type constante =
    | Entier of int
    | Flottant of float
    | Chaine of string

(*
    Étant donné le nombre d'opérateurs binaires (et unaires), il serait mieux de
    proposer un type qui les regroupe ; sinon, cela nécessiterait de faire à chaque
    fois un nombre de cas au moins égal au nombre d'opérateurs.
    Donc, on fait le choix de les regrouper dans des types.
*)

(* Opérateurs binaires *)
type binoprt =
    | Plus | Moins
    | Mult | Div
    | Puissance
    | Egal | Diff
    | Inf | Sup
    | InfEgal | SupEgal
    | Mod | Rem
    | And | Or | Xor
    | AndThen | OrElse

(* Opérateurs unaires *)
type unoprt =
    | Neg
    | Abs
    | Not

(*
    Une expression peut être :
    — soit un identifiant (qualifié ou non) ; en fonction du contexte, cet identifiant
      représentera soit une variable, soit un appel de fonction sans paramètre ;
    — soit une constante ;
    — soit une expression précédée de - ou d'un des mots-clés abs et not ;
    — soit deux expressions séparées par un des symboles ou mots-clés
      + - * / ** = /= <= >= < > mod rem and or xor ; (/= représente l'inégalité) ;
    — soit deux expressions séparées par les mots-clés and then (et coupe-circuit) ;
    — soit deux expressions séparées par les mots-clés or else (ou coupe-circuit) ;
    — soit un identifiant (qualifié ou non) suivi d'une parenthèse ouvrante, d'une liste
      non vide d'expressions séparées par des virgules, et d'une parenthèse fermante ; en
      fonction du contexte, cela représentera soit une conversion de type (si l'identifiant
      est un type et s'il y a une seule expression entre les parenthèses), soit un appel
      de fonction ;
    — soit une expression entre parenthèses.
*)

type expression =
    (* Constante : int, float, string *)
    | Constante of constante
    (* Un identifiant ou une liste d'identifiants *)
    | Ident of quaIdentifiant
    (* Une opération unaire *)
    | UnaOp of unoprt * expression
    (* Une opération binaire *)
    | BinOp of expression * binoprt * expression
    (* Conversion de type ou appel de fonction, d'où le nom « cast or call » *)
    | CastorCall of quaIdentifiant * expression list

(*
    Un type est soit un identifiant (qualifié ou non) seul ; soit un identifiant (qualifié
    ou non), le mot-clé range, deux expressions séparées par .. ; (exemples : Boolean,
    Integer range 0..2**7).
    On ne garde ni range ni '..' : on a juste besoin de savoir que c'est un type range
    et de garder les deux expressions qui le définissent.
*)

type type_ =
    | TypeIdent of quaIdentifiant
    | TypeRange of quaIdentifiant * expression * expression

(* Un type pour pouvoir distinguer les en-têtes de boucle for *)
type fentete =
    | FClassique of expression * expression
    | FType of type_

type choix =
    | CUnique of expression
    | CRange of expression * expression
    (* Tout le reste *)
    | COthers

(* Les étiquettes d'instructions, qui composent avec coreinstr le type instruction *)
type etiquette = identifiant list

(*
    coreinstr a besoin de instruction et instruction a besoin de coreinstr pour être
    défini, donc on a besoin de « and » pour pouvoir définir les deux types en même temps.
*)

(* Il s'agit d'un type qui décrit les instructions en elles-mêmes *)
type coreinstr =
    (* Instruction vide *)
    | Null
    | Affect of quaIdentifiant * expression
    (* Si la liste d'expressions est vide, on se retrouve dans le cas d'un appel de
       procédure sans paramètre *)
    | ProcCall of quaIdentifiant * expression list
    | Goto of identifiant
    (* On gère bien les cas de exit avec et sans nom de boucle *)
    | Exit of identifiant option * expression option
    | Return of expression option
    (* Les noms de fin (end loop x;, end P;) sont vérifiés par le parser, qui lève une
       erreur s'ils diffèrent du nom de début, puis ne sont pas stockés dans l'AST. *)
    | BSimple of identifiant option * instruction list
    | BWhile of identifiant option * expression * instruction list
    (* Un nom de boucle optionnel, un identifiant, un en-tête pour la boucle for qui varie
       (fentete), un booléen pour savoir si c'est reverse ou pas, la liste des instructions *)
    | BFor of identifiant option * identifiant * fentete * bool * instruction list
    (* if, elsif, else : une liste vide à la fin signifie qu'il n'y a pas de else *)
    | If of expression * instruction list * (expression * instruction list) list * instruction list
    | Case of expression * (choix list * instruction list) list
and instruction = etiquette * coreinstr

(* Le mode In ne correspond aussi à rien, comme dit à la question 4 *)
type mode =
    | In
    | Out
    | InOut

(* Une liste d'identifiants, un mode, un identifiant qualifié *)
type parametre = identifiant list * mode * quaIdentifiant

(*
    On va regrouper spécification et définition pour les procédures et fonctions.
    C'est un choix technique qui nous permettra plus tard de définir correctement ce
    qu'est un file, parce qu'avec declaration, on n'a pas vraiment le choix, et des
    choses erronées peuvent vite se glisser dans le code sans qu'on puisse les détecter.
*)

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

type file = definition
