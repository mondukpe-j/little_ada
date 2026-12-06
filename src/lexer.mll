{
  open Parser

  (* Reconnaissance des mots-clés du langage.
     On convertit d'abord l'identifiant en minuscules afin de rendre
     les mots-clés insensibles à la casse.
     Si aucun mot-clé ne correspond, on renvoie un token Id. *)
  let reconnaitre_identifiant s = match String.lowercase_ascii s with
  | "if" -> If
  | "then" -> Then
  | "else" -> Else
  | "elsif" -> Elsif
  | "begin" -> Begin
  | "end" -> End
  | "case" -> Case
  | "when" -> When
  | "others" -> Others
  | "procedure" -> Procedure
  | "function" -> Function
  | "return" -> Return
  | "while" -> While
  | "loop" -> Loop
  | "for" -> For
  | "reverse" -> Reverse
  | "renames" -> Renames
  | "null" -> Null
  | "goto" -> Goto
  | "exit" -> Exit
  | "range" -> Range
  | "constant" -> Constant
  | "type" -> Type
  | "is" -> Is
  | "subtype" -> Subtype
  | "in" -> In
  | "out" -> Out
  | "mod" -> Mod
  | "rem" -> Rem
  | "and" -> And
  | "or" -> Or
  | "xor" -> Xor
  | "not" -> Not
  | "abs" -> Abs
  | id -> Id id

  (* Convertit un caractère représentant un chiffre en sa valeur numérique.
     Fonctionne pour les chiffres hexadécimaux (0 à 9 et A à F).
     Déclenche une exception si le caractère n'est pas valide. *)
  let valeur_chiffre c = match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> invalid_arg "Chiffre invalide"

   (* Vérifie que la base est comprise entre 2 et 16 et que chaque
     chiffre de la chaîne est valide dans cette base.
     Les séparateurs '_' sont ignorés. *)
  let verifier_base b s = b >= 2 && b <= 16 && String.for_all (fun c -> c = '_' || valeur_chiffre c < b) s

  (* Calcule a puissance n par exponentiation rapide.
     Cette méthode divise l'exposant par deux à chaque appel,
     ce qui permet d'obtenir une complexité logarithmique.
     Les exposants négatifs ne sont pas acceptés. *)
  let rec pow a n =
    if n < 0 then invalid_arg "Exposant negatif"
    else if n = 0 then 1
    else
      let p = pow a (n / 2) in
      if n mod 2 = 0 then p * p
      else a * p * p

  (* Convertit une chaîne représentant un nombre en base b
     en un entier décimal.
     Chaque nouveau chiffre est ajouté en multipliant le résultat
     précédent par la base, puis en ajoutant sa valeur.
     Les séparateurs '_' sont ignorés. *)
  let convertir_entier_base b s = String.fold_left (fun acc c ->
    if c = '_' then acc
    else acc * b + valeur_chiffre c)
    0 s

  (* Même principe que convertir_entier_base, mais le résultat
     est un flottant afin de pouvoir représenter des décimales. *)
  let convertir_entier_base_en_float b s = let bf = float_of_int b in
  String.fold_left (fun acc c ->
      if c = '_' then acc
      else acc *. bf +. float_of_int (valeur_chiffre c))
    0. s

  (* Convertit une chaîne de chiffres en entier décimal
     (cas particulier où la base est 10). *)
  let convertir_en_int s = convertir_entier_base 10 s

   (* Extrait la valeur numérique d'un exposant.
     None signifie qu'aucun exposant n'est présent : on retourne 0.
     Some e contient une chaîne de la forme E+2 ou E-3.
     On retire le premier caractère (E ou e) avant la conversion. *)
  let valeur_exposant = function
  | None -> 0
  | Some e -> int_of_string (String.sub e 1 (String.length e - 1))

  (* Convertit un nombre entier écrit en base b en entier décimal.
     Le nombre est d'abord converti sans son exposant, puis multiplié
     par b puissance exposant. *)
  let convertir_en_entier10 b partie_entiere exposant = let result = convertir_entier_base b partie_entiere in
    result * pow b (valeur_exposant exposant)

   (* Convertit un nombre potentiellement décimal écrit en base b
     en flottant décimal.
     1. Convertit la partie entière.
     2. Ajoute les chiffres de la partie décimale en leur attribuant
        successivement les poids 1/b, 1/b², 1/b³, etc.
     3. Applique éventuellement l'exposant.
     Les séparateurs '_' sont ignorés. *)
  let convertir_en_flottant10 b partie_entiere partie_decimale exposant = let result = convertir_entier_base_en_float b partie_entiere in
    let bf = float_of_int b in
    let result = match partie_decimale with
    | None -> result
    | Some pd -> let (r, _) = String.fold_left (fun (acc, p) c ->
        if c = '_' then (acc, p)
        else (acc +. float_of_int (valeur_chiffre c) *. p, p /. bf))
      (result, 1. /. bf) pd in r
    in result *. (bf ** float_of_int (valeur_exposant exposant))

   (* Détermine si une constante numérique doit être représentée
     par un flottant ou par un entier.
     Une partie décimale implique un flottant.
     Un exposant négatif implique également un flottant. *)
  let est_flottant partie_decimale exposant =
    match partie_decimale with
    | Some _ -> true
    | None -> valeur_exposant exposant < 0

   (* Vérifie et convertit une constante numérique.
     Les différentes parties du nombre sont fournies séparément :
     - b : base utilisée ;
     - pi : partie entière ;
     - pd : partie décimale éventuelle ;
     - exp : exposant éventuel.
     
     Si les chiffres ne sont pas valides dans la base indiquée,
     une erreur est déclenchée.
     Sinon, on renvoie le token IntCte ou FloatCte selon le cas. *)
  let decoupe_nombre b pi pd exp =
    if not (verifier_base b pi) ||
       not (match pd with
            | None -> true
            | Some s -> verifier_base b s)
    then failwith "Constante numerique invalide"
    else if est_flottant pd exp then
      FloatCte (convertir_en_flottant10 b pi pd exp)
    else
      IntCte (convertir_en_entier10 b pi exp)
}

(* ------------------------------------------------------------------ *)
(* Définition des expressions régulières utilisées par le lexer       *)
(* ------------------------------------------------------------------ *)

let espace = [' ' '\t' '\r']+
let commentaire = "--" [^ '\n']*

let chiffre = ['0'-'9']
let lettre = ['a'-'z' 'A'-'Z']
let alphanum = chiffre | lettre

(* Identifiant :
   - commence obligatoirement par une lettre ;
   - peut ensuite contenir des lettres ou des chiffres ;
   - un '_' doit être suivi d'un caractère alphanumérique.
   Cela interdit notamment les '_' consécutifs et les '_' finaux. *)
let identifiant = lettre (alphanum | '_' alphanum)*

(* Suite de chiffres décimaux.
   Les séparateurs '_' sont autorisés entre deux chiffres,
   mais pas au début, à la fin ou consécutivement. *)
let suite_de_chiffres = chiffre (chiffre | '_' chiffre)* 

let signe = ['+' '-']
let exposant = ['e' 'E'] signe? suite_de_chiffres

(* Contenu d'une chaîne de caractères.
   Les retours à la ligne et les guillemets isolés sont interdits.
   Deux guillemets consécutifs ("") représentent un guillemet
   à l'intérieur de la chaîne. *)
let constante_chaine = ([^ '\n' '\r' '"'] | "\"\"")*

let constante_decimale = suite_de_chiffres ('.' suite_de_chiffres)? exposant?

(* Chiffres utilisables dans une base allant jusqu'à 16
   (système hexadécimal). *)
let chiffre_etendu = ['0'-'9' 'a'-'f' 'A'-'F']

(* Suite de chiffres étendus, avec les mêmes règles
   concernant les séparateurs '_' que pour les chiffres décimaux. *)
let suite_de_chiffres_etendus = chiffre_etendu (chiffre_etendu | '_' chiffre_etendu)*

let constante_avec_base = suite_de_chiffres '#' suite_de_chiffres_etendus ('.' suite_de_chiffres_etendus)? '#' exposant?

(* ------------------------------------------------------------------ *)
(* Règles lexicales : transformation du texte source en tokens       *)
(* ------------------------------------------------------------------ *)

rule  decoupe = parse

(* ---------------------------- Opérateurs --------------------------- *)
| ":=" { Affect }
| "="  { EQ }
| "/=" { NEQ }
| "<=" { LE }
| ">=" { GE }
| "<"  { LT }
| ">"  { GT }
| "+"  { Plus }
| "-"  { Moins }
| "*"  { Fois }
| "/"  { Div }
| "**" { Pow }


(* --------------------------- Séparateurs --------------------------- *)
| '('  { PG }
| ')'  { PD }
| ';'  { PV }
| ':'  { DP }
| ','  { Vir }
| ".." { DPoint }
| '.'  { Point }
| "<<" { DCG }
| ">>" { DCD }
| "=>" { Fleche }
| '|'  { Barre }


(* -------------------- Espaces et commentaires --------------------- *)

(* Les espaces et les commentaires ne produisent aucun token.
   On rappelle donc récursivement decoupe pour passer à la suite
   du texte source. *)
| espace { decoupe lexbuf }
| commentaire { decoupe lexbuf }
(* À chaque retour à la ligne, on met à jour les informations
   de position du lexer avant de continuer la lecture. *)
| '\n' { Lexing.new_line lexbuf; decoupe lexbuf }


(* -------------------------- Constantes ---------------------------- *)

(* Reconnaissance d'une constante numérique en base 10.
   On extrait séparément la partie entière, la partie décimale
   éventuelle et l'exposant éventuel.
   Ces éléments sont ensuite transmis à decoupe_nombre. *)
| (suite_de_chiffres as partie_entiere) ('.' (suite_de_chiffres as partie_decimale))? (exposant as exp)?
  { decoupe_nombre 10 partie_entiere partie_decimale exp }

(* Reconnaissance d'une constante numérique dans une base comprise
   entre 2 et 16.
   La base est convertie en entier décimal, puis les différentes
   parties du nombre sont transmises à decoupe_nombre. *)
| (suite_de_chiffres as b) '#' (suite_de_chiffres_etendus as partie_entiere) ('.' (suite_de_chiffres_etendus as partie_decimale))? 
  '#' (exposant as exp)?
  { decoupe_nombre (convertir_en_int b) partie_entiere partie_decimale exp }

(* Reconnaissance d'une chaîne de caractères.
   On utilise un Buffer pour construire progressivement
   la chaîne finale.
   
   Les deux guillemets consécutifs ("") sont remplacés
   par un seul guillemet dans la chaîne obtenue.
   Les autres caractères sont simplement recopiés. *)
| '"' (constante_chaine as s) '"' {
    let buf = Buffer.create (String.length s) in let len = String.length s in
    let rec aux i = if i >= len then ()
      else if i + 1 < len && s.[i] = '"' && s.[i + 1] = '"' then begin
        Buffer.add_char buf '"'; 
        aux (i + 2)
      end else begin
        Buffer.add_char buf s.[i];
        aux (i + 1)
      end
    in aux 0; StringCte (Buffer.contents buf)
  }


(* -------------------- Identifiants et mots-clés ------------------- *)

(* Reconnaît un identifiant puis détermine s'il correspond
   à un mot-clé du langage ou à un identifiant classique. *)
| identifiant as s { reconnaitre_identifiant s }


(* -------------------------- Fin du fichier ------------------------ *)

(* Renvoie le token EOF lorsque la fin du texte source est atteinte. *)
| eof { EOF }

(* Si aucun motif précédent ne correspond au caractère rencontré,
   on déclenche une erreur lexicale.
   
   On récupère sa position dans le fichier afin d'indiquer
   précisément la ligne et la colonne de l'erreur.
   Lexing.lexeme permet de récupérer le caractère problématique. *)
| _ { let pos = Lexing.lexeme_start_p lexbuf in
    failwith ( Printf.sprintf 
      "Erreur lexicale ligne %d, colonne %d : caractere inattendu %S"
      pos.pos_lnum
      (pos.pos_cnum - pos.pos_bol + 1)
      (Lexing.lexeme lexbuf)
    )}