%{
open Ast

(* Extrait le nom d'une spécification de procédure ou de fonction.
   Cette fonction permet notamment de vérifier que le nom indiqué
   à la fermeture d'une définition correspond à son nom d'ouverture. *)
let nom_de_spec = function
  | SProcedure (id, _) -> id
  | SFunction (id, _, _) -> id
%}
/* Constantes : les tokens transportent directement leur valeur. */
%token <int> IntCte
%token <float> FloatCte
%token <string> StringCte
/* Identifiants */
%token <string> Id
/* Opérateurs arithmétiques */
%token Plus Moins Fois Div Pow Mod Rem Abs
/* Opérateurs de comparaison */
%token EQ NEQ LE GE LT GT
/* Opérateurs logiques */
%token And Or Xor Not
/* Affectation */
%token Affect
/* Séparateurs */
%token PG PD
%token PV DP Vir
%token DPoint Point
%token DCG DCD
%token Fleche Barre
/* Instructions conditionnelles */
%token If Then Else Elsif
/* Distinction de cas */
%token Case When Others
/* Délimitation des blocs */
%token Begin End
/* Boucles */
%token While Loop For Reverse
/* Procédures et fonctions */
%token Procedure Function Return
/* Déclarations */
%token Constant Type Is Subtype Renames Range
/* Modes des paramètres */
%token In Out
/* Instructions de contrôle */
%token Null Goto Exit
/* Fin de fichier */
%token EOF

/* Symbole de départ de la grammaire.
   L'analyse commence par une définition et doit se terminer
   obligatoirement par le token EOF. */
%start s
%type <Ast.file> s

/* Signatures et définitions de procédures/fonctions. */
%type <Ast.specification> signature specification
%type <Ast.definition> definition
%type <Ast.identifiant * Ast.parametre list> nom_fonction

/* Paramètres d'une procédure ou d'une fonction. */
%type <Ast.parametre list> param_list
%type <Ast.parametre> param
%type <Ast.mode> mode

/* Nom éventuellement présent après End. */
%type <Ast.identifiant option> end

/* Identifiants simples et qualifiés. */
%type <Ast.identifiant> id
%type <Ast.quaIdentifiant> qua_id identifiant
%type <Ast.identifiant list> id_list

/* Déclarations d'objets et de types. */
%type <Ast.declaration> declaration
%type <Ast.expression option> opt_affect
%type <Ast.type_> type
%type <Ast.declaration list> dec_list

/* Expressions. */
%type <Ast.expression> expression
%type <Ast.expression list> exp_list

/* Instructions et leurs différentes composantes. */
%type <Ast.instruction> instruction
%type <Ast.identifiant> label
%type <Ast.etiquette> label_list
%type <Ast.coreinstr> contenu_instruction
%type <Ast.identifiant option> id_exit
%type <Ast.expression option> cond_exit

/* Alternatives d'une instruction Case. */
%type <Ast.choix list * Ast.instruction list> alternative
%type <Ast.choix> choix
%type <Ast.choix list> list_choix
%type <(Ast.choix list * Ast.instruction list) list> alt_list

/* Parties Elsif et Else d'une instruction conditionnelle. */
%type <(Ast.expression * Ast.instruction list) list> elsif
%type <Ast.instruction list> else

/* Boucles et leurs différentes composantes. */
%type <Ast.identifiant option -> Ast.coreinstr> boucle
%type <Ast.fentete> ensemble
%type <bool> opt_rev
%type <Ast.identifiant option * Ast.instruction list> loop

/* Liste d'instructions. */
%type <Ast.instruction list> ins_list


%%

/* ================================================================ */
/*                     PROGRAMME PRINCIPAL                           */
/* ================================================================ */

/* Un fichier contient ici une définition de procédure ou de fonction.
   Le token EOF garantit qu'aucun élément supplémentaire ne suit
   la définition analysée. */
s:
| definition EOF { $1 }


/* ================================================================ */
/*                SIGNATURES ET DÉFINITIONS                          */
/* ================================================================ */

/* Analyse de la signature d'une procédure ou d'une fonction.

   Une procédure possède un nom et éventuellement des paramètres.
   Une fonction possède également un type de retour.

   $1, $2, etc. désignent les valeurs sémantiques des éléments
   de la règle, dans leur ordre d'apparition. */
signature:
| Procedure nom_fonction
    { let (nom, params) = $2 in SProcedure (nom, params) }

| Function nom_fonction Return identifiant
    { let (nom, params) = $2 in SFunction (nom, params, $4) }


/* Une spécification correspond à une signature terminée
   par un point-virgule.
   Elle permet notamment de déclarer une procédure ou une fonction
   sans fournir immédiatement son implémentation. */
specification:
| signature PV { $1 }


/* Définition complète d'une procédure ou d'une fonction.

   Structure :
   signature IS
      déclarations
   BEGIN
      instructions
   END [nom]
   ;

   On vérifie que le nom éventuellement présent après END
   correspond bien au nom de la procédure ou de la fonction.
   
   $1 : signature
   $3 : liste des déclarations
   $5 : liste des instructions
   $6 : nom facultatif après END */
definition:
| signature Is dec_list Begin ins_list end PV
    {
      begin match $6 with
      | Some fin when fin <> nom_de_spec $1 ->
          failwith ("Nom de fin different du nom de la procedure/fonction : " ^ fin)
      | _ -> ()
      end;
      ($1, $3, $5)
    }


/* Analyse du nom d'une procédure ou d'une fonction.
   Les paramètres sont facultatifs.

   Exemples :
   - procedure calculer
   - procedure calculer (a : in Integer) */
nom_fonction:
| id { ($1, []) }
| id PG param_list PD { ($1, $3) }


/* Liste de paramètres séparés par des points-virgules.
   La récursivité permet de gérer un nombre quelconque de paramètres. */
param_list:
| param PV param_list { $1 :: $3 }
| param { [$1] }


/* Un paramètre est composé :
   - d'une ou plusieurs variables ;
   - d'un mode de passage ;
   - d'un type.

   Exemple : x, y : in Integer

   Le résultat est un triplet contenant les identifiants,
   le mode et le type du paramètre. */
param:
| id_list DP mode identifiant { ($1, $3, $4) }


/* Détermine le mode de passage d'un paramètre.
   Le mode In est utilisé par défaut lorsqu'aucun mode n'est précisé. */
mode:
| In { In }
| Out { Out }
| In Out { InOut }
| { In }


/* Analyse de la fermeture d'une définition ou d'une boucle.
   Le nom après END est facultatif.

   Exemples :
   - end
   - end calculer */
end:
| End { None }
| End id { Some $2 }


/* ================================================================ */
/*                       IDENTIFIANTS                                */
/* ================================================================ */

/* Un identifiant simple correspond directement à un token Id. */
id:
| Id { $1 }


/* Identifiant qualifié composé de plusieurs identifiants
   séparés par des points.

   Exemple : Package.SousPackage.Variable

   Chaque identifiant est ajouté à la liste construite. */
qua_id:
| Id Point qua_id { $1 :: $3 }
| Id Point id { [$1; $3] }


/* Un identifiant peut être simple ou qualifié. */
identifiant:
| id { [$1] }
| qua_id { $1 }


/* Liste d'identifiants séparés par des virgules.

   Exemple : x, y, z */
id_list:
| id Vir id_list { $1 :: $3 }
| id { [$1] }


/* ================================================================ */
/*                         DÉCLARATIONS                              */
/* ================================================================ */

/* Analyse des différentes formes de déclarations possibles.

   Déclaration d'un objet avec un type :
      x : Integer;

   Déclaration d'une constante avec un type :
      x : constant Integer := 10;

   Déclaration d'une constante sans type explicite :
      x : constant := 10;

   Déclaration d'un objet sans type explicite :
      x : Integer;

   Déclaration d'un nouveau type par intervalle :
      type Age is range 0 .. 120;

   Déclaration d'un sous-type :
      subtype Positif is Integer;

   Renommage :
      x : Integer renames Package.Variable;

   Il est également possible de déclarer une spécification
   ou une définition de procédure/fonction à l'intérieur
   de la liste des déclarations. */
declaration:
| id_list DP type opt_affect PV
    { DObjet ($1, false, Some $3, $4) }

| id_list DP Constant type opt_affect PV
    { DObjet ($1, true, Some $4, $5) }

| id_list DP Constant opt_affect PV
    { DObjet ($1, true, None, $4) }

| id_list DP opt_affect PV
    { DObjet ($1, false, None, $3) }

| Type id Is Range expression DPoint expression PV
    { Dtype ($2, $5, $7) }

| Subtype id Is type PV
    { DStype ($2, $4) }

| id_list DP type Renames qua_id PV
    { DRenommage ($1, $3, $5) }

| specification
    { DSpecification $1 }

| definition
    { DDefinition $1 }


/* Analyse d'une affectation initiale facultative.
   Si ':=' est présent, on récupère l'expression associée.
   Sinon, on renvoie None. */
opt_affect:
| Affect expression { Some $2 }
| { None }


/* Analyse d'un type.

   Un type peut être :
   - un type identifié par son nom ;
   - un type défini par un intervalle de valeurs.

   Exemples :
   Integer
   Integer range 1 .. 100 */
type:
| identifiant { TypeIdent $1 }
| identifiant Range expression DPoint expression
    { TypeRange ($1, $3, $5) }


/* ================================================================ */
/*                         EXPRESSIONS                               */
/* ================================================================ */

/* Niveau supérieur des expressions : opérateurs logiques.

   Les opérateurs logiques sont construits à partir d'expressions
   relationnelles.

   Les variantes AndThen et OrElse correspondent aux opérateurs
   logiques avec évaluation conditionnelle. */
expression:
| exp_rel { $1 }
| exp_rel And exp_rel { BinOp ($1, And, $3) }
| exp_rel Or exp_rel { BinOp ($1, Or, $3) }
| exp_rel Xor exp_rel { BinOp ($1, Xor, $3) }
| exp_rel And Then exp_rel { BinOp ($1, AndThen, $4) }
| exp_rel Or Else exp_rel { BinOp ($1, OrElse, $4) }


/* Opérateurs relationnels et de comparaison.

   Les deux opérandes sont des expressions additives.
   Chaque règle construit une opération binaire dans l'AST. */
exp_rel:
| exp_add { $1 }
| exp_add EQ exp_add { BinOp ($1, Egal, $3) }
| exp_add NEQ exp_add { BinOp ($1, Diff, $3) }
| exp_add LE exp_add { BinOp ($1, InfEgal, $3) }
| exp_add GE exp_add { BinOp ($1, SupEgal, $3) }
| exp_add LT exp_add { BinOp ($1, Inf, $3) }
| exp_add GT exp_add { BinOp ($1, Sup, $3) }


/* Opérateurs additifs.
   La récursivité à gauche permet de construire des expressions
   contenant plusieurs additions ou soustractions.

   Exemple : a + b - c */
exp_add:
| exp_mult { $1 }
| exp_add Plus exp_mult { BinOp ($1, Plus, $3) }
| exp_add Moins exp_mult { BinOp ($1, Moins, $3) }


/* Opérateurs multiplicatifs.
   Ils sont analysés à partir des expressions de puissance.

   Exemple : a * b / c */
exp_mult:
| exp_pow { $1 }
| exp_mult Fois exp_pow { BinOp ($1, Mult, $3) }
| exp_mult Div exp_pow { BinOp ($1, Div, $3) }
| exp_mult Mod exp_pow { BinOp ($1, Mod, $3) }
| exp_mult Rem exp_pow { BinOp ($1, Rem, $3) }


/* Opérateurs de puissance et opérateurs unaires.

   Les opérateurs unaires sont :
   - le signe moins ;
   - la négation logique Not ;
   - la valeur absolue Abs.

   Les opérandes sont analysés au niveau des atomes. */
exp_pow:
| exp_atome { $1 }
| exp_atome Pow exp_atome { BinOp ($1, Puissance, $3) }
| Moins exp_atome { UnaOp (Neg, $2) }
| Not exp_atome { UnaOp (Not, $2) }
| Abs exp_atome { UnaOp (Abs, $2) }


/* Éléments de base d'une expression.

   Un atome peut être :
   - un identifiant ;
   - une constante entière, flottante ou textuelle ;
   - un appel de fonction ou une conversion de type ;
   - une expression entourée de parenthèses.

   Les parenthèses permettent de modifier l'ordre naturel
   d'évaluation des expressions. */
exp_atome:
| identifiant { Ident $1 }
| IntCte { Constante (Entier $1) }
| FloatCte { Constante (Flottant $1) }
| StringCte { Constante (Chaine $1) }
| identifiant PG exp_list PD { CastorCall ($1, $3) }
| PG expression PD { $2 }


/* ================================================================ */
/*                    LISTES DE DÉCLARATIONS                         */
/* ================================================================ */

/* Liste potentiellement vide de déclarations.
   Chaque nouvelle déclaration est ajoutée au début de la liste. */
dec_list:
| declaration dec_list { $1 :: $2 }
| { [] }


/* ================================================================ */
/*                           INSTRUCTIONS                             */
/* ================================================================ */

/* Une instruction peut être précédée d'une ou plusieurs étiquettes.
   Si aucune étiquette n'est présente, on utilise une liste vide.

   Une instruction est représentée par un couple :
   (liste des étiquettes, contenu de l'instruction). */
instruction:
| label_list contenu_instruction { ($1, $2) }
| contenu_instruction { ([], $1) }


/* Une étiquette est un identifiant encadré par << et >>.

   Exemple : <<debut>> */
label:
| DCG id DCD { $2 }


/* Liste d'étiquettes éventuellement associées à une instruction. */
label_list:
| label { [$1] }
| label label_list { $1 :: $2 }


/* Liste d'expressions séparées par des virgules.
   Utilisée notamment pour les arguments des appels de fonctions
   et de procédures. */
exp_list:
| expression { [$1] }
| expression Vir exp_list { $1 :: $3 }


/* ================================================================ */
/*                   CONTENU DES INSTRUCTIONS                        */
/* ================================================================ */

/* Analyse des différentes instructions du langage.

   - Null : instruction vide.
   - Affect : affectation d'une expression à un identifiant.
   - ProcCall : appel de procédure.
   - Boucles : While, For ou boucle simple.
   - If : instruction conditionnelle.
   - Case : sélection parmi plusieurs alternatives.
   - Goto : saut vers une étiquette.
   - Exit : sortie d'une boucle, éventuellement conditionnelle.
   - Return : retour depuis une fonction ou une procédure. */
contenu_instruction:
| Null PV { Null }
| identifiant Affect expression PV { Affect ($1, $3) }
| identifiant PV { ProcCall ($1, []) }
| identifiant PG exp_list PD PV { ProcCall ($1, $3) }
| id DP boucle PV { $3 (Some $1) }
| boucle PV { $1 None }
| If expression Then ins_list elsif else End If PV { If ($2, $4, $5, $6) }
| Case expression Is alt_list End Case PV { Case ($2, $4) }
| Goto id PV { Goto $2 }
| Exit id_exit cond_exit PV { Exit ($2, $3) }
| Return PV { Return None }
| Return expression PV { Return (Some $2) }


/* ================================================================ */
/*                     INSTRUCTIONS DE CONTRÔLE                      */
/* ================================================================ */

/* Nom facultatif de la boucle concernée par une instruction Exit.
   Permet notamment de sortir d'une boucle identifiée par son nom. */
id_exit:
| id { Some $1 }
| { None }


/* Condition facultative associée à une instruction Exit.

   Exemple : exit when condition;

   Si aucune condition n'est présente, la sortie est inconditionnelle. */
cond_exit:
| When expression { Some $2 }
| { None }


/* ================================================================ */
/*                    INSTRUCTION CASE                              */
/* ================================================================ */

/* Une alternative de Case est constituée :
   - du mot-clé When ;
   - d'une liste de choix possibles ;
   - d'une flèche ;
   - d'une liste d'instructions à exécuter.

   Les choix et les instructions sont regroupés dans un couple. */
alternative:
| When list_choix Fleche ins_list { ($2, $4) }


/* Analyse d'un choix dans une instruction Case.

   Un choix peut être :
   - une valeur unique ;
   - un intervalle de valeurs ;
   - Others, qui représente tous les cas restants. */
choix:
| expression { CUnique $1 }
| expression DPoint expression { CRange ($1, $3) }
| Others { COthers }


/* Liste de choix séparés par des barres verticales.

   Exemple : when 1 | 2 | 3 => ... */
list_choix:
| choix Barre list_choix { $1 :: $3 }
| choix { [$1] }


/* Liste des différentes alternatives d'un Case.
   Chaque alternative correspond à un bloc When. */
alt_list:
| alternative alt_list { $1 :: $2 }
| alternative { [$1] }


/* ================================================================ */
/*                 INSTRUCTION CONDITIONNELLE IF                     */
/* ================================================================ */

/* Liste des branches Elsif.

   Chaque branche contient :
   - une condition ;
   - une liste d'instructions.

   La récursivité permet d'enchaîner plusieurs branches Elsif.
   La liste peut être vide si aucune branche Elsif n'est présente. */
elsif:
| Elsif expression Then ins_list elsif { ($2, $4) :: $5 }
| { [] }


/* Branche Else facultative.
   Elle contient uniquement une liste d'instructions.
   En l'absence de Else, on renvoie une liste vide. */
else:
| Else ins_list { $2 }
| { [] }


/* ================================================================ */
/*                            BOUCLES                                */
/* ================================================================ */

/* Analyse des différentes formes de boucles :
   - boucle While ;
   - boucle For ;
   - boucle simple Loop.

   Cette règle renvoie une fonction qui attend le nom éventuel
   de la boucle.

   Cette organisation permet de gérer les deux syntaxes :
      nom : loop ... end loop nom;
      loop ... end loop;

   Le nom de début est donc transmis après l'analyse de la boucle.

   Dans chaque cas, on vérifie la cohérence entre le nom placé
   avant la boucle et celui éventuellement présent après End Loop. */
boucle:
| While expression loop
    {
      fun nom_debut ->
        let (nom_fin, instrs) = $3 in
        (* Vérifie la cohérence des noms de la boucle. *)
        begin match (nom_debut, nom_fin) with
        | (None, Some f) -> failwith ("Nom de fin de boucle inattendu : " ^ f)
        | (Some d, Some f) when d <> f -> failwith ("Nom de fin de boucle different : " ^ f)
        | _ -> ()
        end;
        (* Construction d'une boucle While dans l'AST. *)
        BWhile (nom_debut, $2, instrs)
    }
| For id In opt_rev ensemble loop
    {
      fun nom_debut ->
        let (nom_fin, instrs) = $6 in
        (* Vérifie la cohérence des noms de la boucle. *)
        begin match (nom_debut, nom_fin) with
        | (None, Some f) -> failwith ("Nom de fin de boucle inattendu : " ^ f)
        | (Some d, Some f) when d <> f -> failwith ("Nom de fin de boucle different : " ^ f)
        | _ -> ()
        end;
        (* Construction d'une boucle For.
           On transmet :
           - le nom éventuel de la boucle ;
           - la variable d'itération ;
           - l'ensemble parcouru ;
           - le sens de parcours ;
           - les instructions du corps. *)
        BFor (nom_debut, $2, $5, $4, instrs)
    }
| loop
    {
      fun nom_debut ->
        let (nom_fin, instrs) = $1 in
        (* Vérifie la cohérence des noms de la boucle. *)
        begin match (nom_debut, nom_fin) with
        | (None, Some f) -> failwith ("Nom de fin de boucle inattendu : " ^ f)
        | (Some d, Some f) when d <> f -> failwith ("Nom de fin de boucle different : " ^ f)
        | _ -> ()
        end;
        (* Construction d'une boucle simple. *)
        BSimple (nom_debut, instrs)
    }


/* ================================================================ */
/*                  ENSEMBLES PARCOURUS PAR FOR                      */
/* ================================================================ */

/* Analyse de l'ensemble sur lequel porte une boucle For.

   Trois formes sont possibles :

   - Un type identifié :
       for i in Integer loop ...

   - Un intervalle associé à un type :
       for i in Integer range 1 .. 10 loop ...

   - Un intervalle classique :
       for i in 1 .. 10 loop ...

   FType représente les deux premières formes.
   FClassique représente la dernière. */
ensemble:
| identifiant { FType (TypeIdent $1) }
| identifiant Range expression DPoint expression { FType (TypeRange ($1, $3, $5)) }
| expression DPoint expression { FClassique ($1, $3) }


/* Indique si une boucle For utilise le mot-clé Reverse.
   Renvoie true si Reverse est présent, false sinon. */
opt_rev:
| Reverse { true }
| { false }


/* Corps d'une boucle Loop.

   Structure :
      loop
        instructions
      end loop [nom]

   Le résultat est un couple contenant :
   - le nom facultatif après End Loop ;
   - la liste des instructions du corps. */
loop:
| Loop ins_list End Loop
    { (None, $2) }

| Loop ins_list End Loop id
    { (Some $5, $2) }


/* ================================================================ */
/*                     LISTES D'INSTRUCTIONS                         */
/* ================================================================ */

/* Liste non vide d'instructions.

   Chaque instruction est ajoutée au début de la liste.
   Cette règle est utilisée pour représenter le contenu des blocs
   Begin/End, des boucles et des différentes branches conditionnelles. */
ins_list:
| instruction ins_list { $1 :: $2 }
| instruction { [$1] }