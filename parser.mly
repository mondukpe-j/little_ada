%{
    open Ast

    (* Fonction auxiliaire pour extraire le nom d'une spécification *)
    let nom_de_spec = function
      | SProcedure (id, _) -> id
      | SFunction (id, _, _) -> id
%}
/* Constantes */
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

/* ========================================= */
/* Priorités et associativités des opérateurs */
/* De la priorité la plus faible à la forte  */
/* ========================================= */

/* Opérateurs logiques */
%nonassoc And Or Xor
/* Opérateurs de comparaison */
%nonassoc EQ NEQ LE GE LT GT
/* Opérateurs additifs et moins unaire */
%left Plus Moins
/* Opérateurs multiplicatifs */
%left Fois Div Mod Rem
/* Puissance et opérateurs unaires */
%nonassoc Pow Not Abs UMoins

%start s
%type <Ast.file> s
%type <Ast.specification> signature specification
%type <Ast.definition> definition
%type <Ast.identifiant * Ast.parametre list> nom_fonction
%type <Ast.parametre list> param_list
%type <Ast.parametre> param
%type <Ast.mode> mode
%type <Ast.identifiant option> end
%type <Ast.identifiant> id
%type <Ast.quaIdentifiant> qua_id identifiant
%type <Ast.identifiant list> id_list
%type <Ast.declaration> declaration
%type <Ast.expression option> opt_affect
%type <Ast.type_> type
%type <Ast.expression> expression
%type <Ast.declaration list> dec_list
%type <Ast.instruction> instruction
%type <Ast.identifiant> label
%type <Ast.etiquette> label_list
%type <Ast.expression list> exp_list
%type <Ast.coreinstr> contenu_instruction
%type <Ast.identifiant option> id_exit
%type <Ast.expression option> cond_exit
%type <Ast.choix list * Ast.instruction list> alternative
%type <Ast.choix> choix
%type <Ast.choix list> list_choix
%type <(Ast.choix list * Ast.instruction list) list> alt_list
%type <(Ast.expression * Ast.instruction list) list> elsif
%type <Ast.instruction list> else
%type <Ast.identifiant option -> Ast.coreinstr> boucle
%type <Ast.fentete> ensemble
%type <bool> opt_rev
%type <Ast.identifiant option * Ast.instruction list> loop
%type <Ast.instruction list> ins_list

%%

s:
| definition EOF { $1 }

signature:
| Procedure nom_fonction { let (nom, params) = $2 in SProcedure (nom, params) }
| Function nom_fonction Return identifiant { let (nom, params) = $2 in SFunction (nom, params, $4) }

specification:
| signature PV { $1 }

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

nom_fonction:
| id { ($1, []) }
| id PG param_list PD { ($1, $3) }

param_list:
| param PV param_list { $1 :: $3 }
| param { [$1] }

param:
| id_list DP mode identifiant { ($1, $3, $4) }

mode:
| In { In }
| Out { Out }
| In Out { InOut }
| { In }

end:
| End { None }
| End id { Some $2 }

id:
| Id { $1 }

qua_id:
| Id Point qua_id { $1 :: $3 }
| Id Point id { [$1; $3] }

identifiant:
| id { [$1] }
| qua_id { $1 }

id_list:
| id Vir id_list { $1 :: $3 }
| id { [$1] }

/* Pour la déclaration d'objets le sujet dit que la présence du mot clé constant, le type et l'affectation sont optionnels. */
declaration:
| id_list DP type opt_affect PV { DObjet ($1, false, Some $3, $4) }
| id_list DP Constant type opt_affect PV { DObjet ($1, true, Some $4, $5) }
| id_list DP Constant opt_affect PV { DObjet ($1, true, None, $4) }
| id_list DP opt_affect PV { DObjet ($1, false, None, $3) }
| Type id Is Range expression DPoint expression PV { Dtype ($2, $5, $7) }
| Subtype id Is type PV { DStype ($2, $4) }
| id_list DP type Renames qua_id PV { DRenommage ($1, $3, $5) }
| specification { DSpecification $1 }
| definition { DDefinition $1 }

opt_affect:
| Affect expression { Some $2 }
| { None }

type:
| identifiant { TypeIdent $1 }
| identifiant Range expression DPoint expression { TypeRange ($1, $3, $5) }

expression:
| identifiant { Ident $1 }
| IntCte { Constante (Entier $1) }
| FloatCte { Constante (Flottant $1) }
| StringCte { Constante (Chaine $1) }
| identifiant PG exp_list PD { CastorCall ($1, $3) }
| PG expression PD { $2 }
/* Opérateurs binaires */
| expression Plus expression { BinOp ($1, Plus, $3) }
| expression Moins expression { BinOp ($1, Moins, $3) }
| expression Fois expression { BinOp ($1, Mult, $3) }
| expression Div expression { BinOp ($1, Div, $3) }
| expression Pow expression { BinOp ($1, Puissance, $3) }
| expression Mod expression { BinOp ($1, Mod, $3) }
| expression Rem expression { BinOp ($1, Rem, $3) }
| expression EQ expression { BinOp ($1, Egal, $3) }
| expression NEQ expression { BinOp ($1, Diff, $3) }
| expression LE expression { BinOp ($1, InfEgal, $3) }
| expression GE expression { BinOp ($1, SupEgal, $3) }
| expression LT expression { BinOp ($1, Inf, $3) }
| expression GT expression { BinOp ($1, Sup, $3) }
| expression And expression { BinOp ($1, And, $3) }
| expression Or expression { BinOp ($1, Or, $3) }
| expression Xor expression { BinOp ($1, Xor, $3) }
| expression And Then expression %prec And { BinOp ($1, AndThen, $4) }
| expression Or Else expression %prec Or { BinOp ($1, OrElse, $4) }
/* Opérateurs unaires */
| Moins expression %prec UMoins { UnaOp (Neg, $2) }
| Not expression { UnaOp (Not, $2) }
| Abs expression { UnaOp (Abs, $2) }

dec_list:
| declaration dec_list { $1 :: $2 }
| { [] }

instruction:
| label_list contenu_instruction { ($1, $2) }
| contenu_instruction { ([], $1) }

label:
| DCG id DCD { $2 }

label_list:
| label { [$1] }
| label label_list { $1 :: $2 }

exp_list:
| expression { [$1] }
| expression Vir exp_list { $1 :: $3 }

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

id_exit:
| id { Some $1 }
| { None }

cond_exit:
| When expression { Some $2 }
| { None }

alternative:
| When list_choix Fleche ins_list { ($2, $4) }

choix:
| expression { CUnique $1 }
| expression DPoint expression { CRange ($1, $3) }
| Others { COthers }

list_choix:
| choix Barre list_choix { $1 :: $3 }
| choix { [$1] }

alt_list:
| alternative alt_list { $1 :: $2 }
| alternative { [$1] }

elsif:
| Elsif expression Then ins_list elsif { ($2, $4) :: $5 }
| { [] }

else:
| Else ins_list { $2 }
| { [] }

boucle:
| While expression loop
    { fun nom_debut ->
        let (nom_fin, instrs) = $3 in
        begin match (nom_debut, nom_fin) with
        | (None, Some f) -> failwith ("Nom de fin de boucle inattendu : " ^ f)
        | (Some d, Some f) when d <> f -> failwith ("Nom de fin de boucle different : " ^ f)
        | _ -> ()
        end;
        BWhile (nom_debut, $2, instrs)
    }
| For id In opt_rev ensemble loop
    { fun nom_debut ->
        let (nom_fin, instrs) = $6 in
        begin match (nom_debut, nom_fin) with
        | (None, Some f) -> failwith ("Nom de fin de boucle inattendu : " ^ f)
        | (Some d, Some f) when d <> f -> failwith ("Nom de fin de boucle different : " ^ f)
        | _ -> ()
        end;
        BFor (nom_debut, $2, $5, $4, instrs)
    }
| loop
    { fun nom_debut ->
        let (nom_fin, instrs) = $1 in
        begin match (nom_debut, nom_fin) with
        | (None, Some f) -> failwith ("Nom de fin de boucle inattendu : " ^ f)
        | (Some d, Some f) when d <> f -> failwith ("Nom de fin de boucle different : " ^ f)
        | _ -> ()
        end;
        BSimple (nom_debut, instrs)
    }

ensemble:
| identifiant { FType (TypeIdent $1) }
| identifiant Range expression DPoint expression { FType (TypeRange ($1, $3, $5)) }
| expression DPoint expression { FClassique ($1, $3) }

opt_rev:
| Reverse { true }
| { false }

loop:
| Loop ins_list End Loop { (None, $2) }
| Loop ins_list End Loop id { (Some $5, $2) }

ins_list:
| instruction ins_list { $1 :: $2 }
| instruction { [$1] }