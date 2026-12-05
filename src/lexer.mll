{
  open Parser

  (*Fonction qui convertit une chaine de caractère en chaine de caractère miniscule puis renvoie *)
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

  let valeur_chiffre c = match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> invalid_arg "Chiffre invalide"

  (*Renvoie vraie si la chaine de caractère représente un nombre en base b*)
  let verifier_base b s = b >= 2 && b <= 16 && String.for_all (fun c -> c = '_' || valeur_chiffre c < b) s

  let rec pow a n =
    if n < 0 then invalid_arg "Exposant negatif"
    else if n = 0 then 1
    else
      let p = pow a (n / 2) in
      if n mod 2 = 0 then p * p
      else a * p * p

  (*Convertis la chaine s en un entier de base b*)
  let convertir_entier_base b s = String.fold_left (fun acc c ->
    if c = '_' then acc
    else acc * b + valeur_chiffre c)
    0 s

  (*Convertis la partie entiere d'une chaine s en float*)
  let convertir_entier_base_en_float b s = let bf = float_of_int b in
  String.fold_left (fun acc c ->
      if c = '_' then acc
      else acc *. bf +. float_of_int (valeur_chiffre c))
    0. s

  (*Convertis la chaine s en un entier de base 10*)
  let convertir_en_int s = convertir_entier_base 10 s

  let valeur_exposant = function
  | None -> 0
  | Some e -> int_of_string (String.sub e 1 (String.length e - 1))

  (*Convertis une suite de chiffre en entier en base 10*)
  let convertir_en_entier10 b partie_entiere exposant = let result = convertir_entier_base b partie_entiere in
    result * pow b (valeur_exposant exposant)

  (*Convertis une suite de chiffre en flottant en base 10*)
  let convertir_en_flottant10 b partie_entiere partie_decimale exposant = let result = convertir_entier_base_en_float b partie_entiere in
    let bf = float_of_int b in
    let result = match partie_decimale with
    | None -> result
    | Some pd -> let (r, _) = String.fold_left (fun (acc, p) c ->
        if c = '_' then (acc, p)
        else (acc +. float_of_int (valeur_chiffre c) *. p, p /. bf))
      (result, 1. /. bf) pd in r
    in result *. (bf ** float_of_int (valeur_exposant exposant))

  (*Renvoie true si la suite de chiffre représente un nombre flottant et faux sinon*)
  let est_flottant partie_decimale exposant =
    match partie_decimale with
    | Some _ -> true
    | None -> valeur_exposant exposant < 0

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

let espace = [' ' '\t' '\r']+
let commentaire = "--" [^ '\n']*

let chiffre = ['0'-'9']
let lettre = ['a'-'z' 'A'-'Z']
let alphanum = chiffre | lettre
let identifiant = lettre (alphanum | '_' alphanum)*
let suite_de_chiffres = chiffre (chiffre | '_' chiffre)* 
let signe = ['+' '-']
let exposant = ['e' 'E'] signe? suite_de_chiffres

let constante_chaine = ([^ '\n' '\r' '"'] | "\"\"")*

let constante_decimale = suite_de_chiffres ('.' suite_de_chiffres)? exposant?

let chiffre_etendu = ['0'-'9' 'a'-'f' 'A'-'F']
let suite_de_chiffres_etendus = chiffre_etendu (chiffre_etendu | '_' chiffre_etendu)*
let constante_avec_base = suite_de_chiffres '#' suite_de_chiffres_etendus ('.' suite_de_chiffres_etendus)? '#' exposant?

rule  decoupe = parse

(* Opérateurs *)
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

(* Séparateurs *)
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

(* Espaces et commentaires *)
| espace { decoupe lexbuf }
| commentaire { decoupe lexbuf }
| '\n' { Lexing.new_line lexbuf; decoupe lexbuf }

(*Constantes*)
| (suite_de_chiffres as partie_entiere) ('.' (suite_de_chiffres as partie_decimale))? (exposant as exp)?
  { decoupe_nombre 10 partie_entiere partie_decimale exp }
| (suite_de_chiffres as b) '#' (suite_de_chiffres_etendus as partie_entiere) ('.' (suite_de_chiffres_etendus as partie_decimale))? 
  '#' (exposant as exp)?
  { decoupe_nombre (convertir_en_int b) partie_entiere partie_decimale exp }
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

(*Identifiants et mots-clés*)
| identifiant as s { reconnaitre_identifiant s }

| eof { EOF }
| _ { let pos = Lexing.lexeme_start_p lexbuf in
    failwith ( Printf.sprintf 
      "Erreur lexicale ligne %d, colonne %d : caractere inattendu %S"
      pos.pos_lnum
      (pos.pos_cnum - pos.pos_bol + 1)
      (Lexing.lexeme lexbuf)
    )}