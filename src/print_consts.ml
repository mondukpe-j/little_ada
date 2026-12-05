open Ast

(*Affiche la constante cte*)
let print_const cte = let open Printf in match cte with
| Entier i -> printf "%d\n" i
| Flottant f -> printf "%g\n" f
| Chaine s -> printf "%s\n" s

(*Affiche toutes les constantes présentes dans une expression, chaque constante étant placé sur une ligne.*)
let rec print_consts_in_exp exp = match exp with
| Constante c -> print_const c
| UnaOp (_, e) -> print_consts_in_exp e
| BinOp (e1, _, e2) -> print_consts_in_exp e1; print_consts_in_exp e2
| CastorCall (_, lexp) -> List.iter (print_consts_in_exp) lexp
| _ -> ()

(*Affiche toutes les constantes présentes dans un type, chaque constante étant placé sur une ligne.*)
let print_consts_in_type t = match t with
| TypeRange (_, e1, e2) -> print_consts_in_exp e1; print_consts_in_exp e2
| _ -> ()

let print_const_in_fentete f = match f with
| FClassique (e1, e2) -> print_consts_in_exp e1; print_consts_in_exp e2
| FType t -> print_consts_in_type t

(*Affiche toutes les constantes présentes dans un choix, chaque constante étant placé sur une ligne.*)
let print_consts_in_choice c = match c with
| CUnique exp -> print_consts_in_exp exp
| CRange (e1, e2) -> print_consts_in_exp e1; print_consts_in_exp e2
| _ -> ()

(*Affiche toutes les constantes présentes dans une instruction, chaque constante étant placé sur une ligne.*)
let rec print_consts_in_ins i = match i with
| Affect (_, exp) -> print_consts_in_exp exp
| ProcCall (_, lexp) -> List.iter (print_consts_in_exp) lexp
| Exit (_, opt_exp) | Return opt_exp -> Option.iter print_consts_in_exp opt_exp
| BSimple (_, li) -> let _, lci = List.split li in List.iter (print_consts_in_ins) lci 
| BWhile (_, exp, li) -> print_consts_in_exp exp; let _, lci = List.split li in List.iter (print_consts_in_ins) lci 
| BFor (_, _, f, _, li) -> print_const_in_fentete f; let _, lci = List.split li in List.iter (print_consts_in_ins) lci 
| If (e1, li1, lei, li2) -> print_consts_in_exp e1;
    let _, lci1 = List.split li1 in List.iter (print_consts_in_ins) lci1;
    let _, lci2 = List.split li2 in List.iter (print_consts_in_ins) lci2;
    let (lexp, lli) = List.split lei in List.iter (print_consts_in_exp) lexp; 
    List.iter (fun li -> let _, lci = List.split li in List.iter (print_consts_in_ins) lci) lli
| Case (exp, lclil) -> print_consts_in_exp exp; 
    List.iter (fun (lc, li) -> List.iter (print_consts_in_choice) lc; 
        let _, lci = List.split li in List.iter (print_consts_in_ins) lci) lclil
| _ -> ()

(*Affiche toutes les constantes présentes dans une déclaration, chaque constante étant placé sur une ligne.*)
let rec print_consts_in_dec dec = match dec with
| DObjet (_, _, opt_type, opt_exp) -> Option.iter print_consts_in_type opt_type; Option.iter print_consts_in_exp opt_exp
| Dtype (_, exp1, exp2) -> print_consts_in_exp exp1; print_consts_in_exp exp2
| DStype (_, t) | DRenommage (_, t, _) -> print_consts_in_type t
| DDefinition (_, ld, li) -> List.iter (print_consts_in_dec) ld; let _, lci = List.split li in List.iter (print_consts_in_ins) lci 
| _ -> ()

(*Affiche toutes les constantes présentes dans l'AST, chaque constante étant placé sur une ligne.*)
let rec print_consts ast = let (_, dec_list, ins_list) = ast in
List.iter (print_consts_in_dec) dec_list; let _, lci = List.split ins_list in List.iter (print_consts_in_ins) lci