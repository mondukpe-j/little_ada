(* Question 1 : définition  *)

(*
    D'après  la description du  sujet , l'AST  garde la structure , les valeurs, et  les  noms 
    normalisés (tout  en  minuscule  peut  etre  , puisque  la casse  n'est  pas  importante).
    On a  pas  besoin des  éléments  qui  sont  principalement là pour  la  lecture  du  texte 
    comme les parenthèses,  les  points  virgules , les underscores , ou la  casse.
*)

(*
    Comme il y  a des truc  qu'on  a  pas  besoin  de garder dans l'AST, on les oublie  et on  
    ne garde que les éléments  qui  sont  nécessaires aux analyses. Ainsi, un  identifiant
    est chaine de charactère  normalisé  (tout  en  minuscule) . Un identifiant qualifié est une liste 
    d'identifiants .
*)

type identifiant = string
type quaIdentifiant = identifiant list

(*
    Si on part  du  principe  qu'on  ne laisse  pas  les symboles  possibles au niveau des  
    constantes et on  les calcul directment , on  arrive  à trois  type  principaux pour
    les constantes : int  ,  float ,  et  string ,  on retient  donc  le constructeur
*)



type  constante =
    | Entier of  int
    | Flottant  of  float
    | Chaine of  string


(*
    Étant donné  le nombre  d'opérateurs  binaires (unaire ) ,  il  serait  mieux  de 
    proposer  un  type  qui  les regroupe  sinon,  cela  nécessiterait  de faire  à 
    chaque  fois  un  minimum  de cas  qui  est  égal  au  nombre  d'opérateurs  .
    Donc, on  fait  le choix  de les regrouper  dans  des types 
*)

type binoprt =  (*binaire operateur*)
    | Plus | Moins
    | Mult | Div
    | Puissance
    | Egal | Diff
    | Inf | Sup
    | InfEgal | SupEgal
    | Mod | Rem
    | And | Or | Xor
    | AndThen | OrElse

type unoprt =  (*unaire operateur*)
    | Neg
    | Abs
    | Not

(*
    Une expression peut être :
    — soit un identifiant (qualifié ou non) ; en fonction du contexte, cet identifiant repré-
    sentera soit une variable, soit un appel de fonction sans paramètre ;
    — soit une constante ;
    — soit une expression précédée de - ou d’un des mots-clés abs et not ;
    — soit deux expressions séparées par un des symboles ou mots-clés
    + - * / ** = /= <= >= < > mod rem and or xor ; (/= représente l’inégalité) ;
    — soit deux expressions séparées par les mots-clés and then (et coupe-circuit) ;
    — soit deux expressions séparées par les mots-clés or else (ou coupe-circuit) ;
    — soit un identifiant (qualifié ou non) suivi d’une parenthèse ouvrante, d’une liste
    non-vide d’expressions séparées par des virgules, et d’une parenthèse fermante ; en
    fonction du contexte, cela représentera soit une conversion de type (si l’identifiant
    est un type et s’il y a une seule expression entre les parenthèses), soit un appel de
    fonction ;
    — soit une expression entre parenthèses.
*)

type expression =
    | Constante of constante  (* Constante  :  int , float , string *)
    | Ident of quaIdentifiant  (* un  identifiant ou une liste  d'identifiants  *)
    | UnaOp of unoprt * expression (*Une operation unaire *)
    | BinOp of expression * binoprt * expression (* Une operation binaire *)
    | CastorCall of quaIdentifiant * expression list (* Conversion de type ou appel de fonction  d'ou le  nom  cast  or call*)


(*
    Un type est soit un identifiant (qualifié ou non) seul ; soit un identifiant (qualifié
    ou non), le mot-clé range, deux expressions séparées par .. ; (exemples : Boolean,
    Integer range 0..2**7).
    On ne garde pas Range , ni   '..' ,  on  a juste besoin de savoir que c'est un type range
     et de garder les deux expressions qui le définissent.
*)

type type_ = 
    | TypeIdent of  quaIdentifiant 
    | TypeRange of quaIdentifiant * expression * expression


(*
    null;
x := e;
proc; et proc(e1, e2);
goto etiquette;
exit;, exit maboucle;, exit when x < 0;, exit maboucle when x < 0;
return; et return e;
    On ne garde pas les mots-clés null, proc, goto, exit, return, ni les points-virgules.
    On ne garde pas non plus le nom de la boucle pour exit maboucle et on ne garde pas
    l’étiquette pour goto etiquette. On ne garde que l’expression de retour pour return e
    et l’expression de condition pour exit when x < 0.
*)

(*Un type pour pourvoir  distinguer les entêtes de boucle for*)
type fentete =
    | FClassique of expression * expression
    | FType of type_

type choix =
    | CUnique of expression
    | CRange of expression * expression
    | COthers (*Tout  le reste  *)

(*Les étiquettes de fonctions  qui  ensemble  avec coreinstr composennt le type  instruction*)
type etiquette = identifiant list

type coreinstr =  (*il  s'agit  d'un  type  qui  décrit  les instructions  en elle  meme*)
    | Null (*intruction vide*)
    | Affect of quaIdentifiant * expression  
    | ProcCall of quaIdentifiant * expression list (* si  expression list  est une liste  vide  ,  on se retrouve  dans  le  cas  d'un  appel  de  procédure sans  paramètre *)
    | Goto of identifiant
    | Exit of identifiant option * expression option (*on  gère bien  les cas  de  exit  avec  et  sans  nom  de  boucle *)
    | Return of expression option
    (*Les noms de fin (end loop x;, end P;) sont vérifiés par le parser, qui lève une erreur 
    s'ils diffèrent du nom de début, puis ne sont pas stockés dans l'AST.*)
    | BSimple of identifiant option * instruction list
    | BWhile of identifiant  option * expression * instruction list
    | BFor of identifiant option * identifiant * fentete * bool * instruction list (*un nom  de boucle  optionnnel , un identifiant , 
    une entete pour la  boucle for  qui  varie (fentete) ,  un  bool  pour  savoir  si  c'est  reverse  ou pas pas ,  la liste  des
    instructions
    *)
    | If of expression * instruction list * (expression * instruction list) list * instruction list (*if  ,  elsif  ,  else : une  liste  vide  a  la fin  signifie  qu'il  n'y  en  a pas*)
    | Case of expression * (choix list * instruction list) list
(*
     coreinstr a besoin de instrution et instruction a besoin de coreinstr  pour  être défini  
,  donc  on  a  besoin  de  and pour  pouvoir  définir  les  deux  types  en  même  temps.
*)
and instruction = etiquette * coreinstr







