let () =
  (* Vérifier qu'un fichier a bien été passé en argument *)
  if Array.length Sys.argv < 2 then begin
    Printf.eprintf "Usage: %s <fichier.ada>\n" Sys.argv.(0);
    exit 1
  end;

  let filename = Sys.argv.(1) in
  (* Ouverture du fichier et initialisation du buffer de Lexing *)
  let ic = open_in filename in let lexbuf = Lexing.from_channel ic in
  try
    (* Lancement du parser *)
    let ast = Parser.file Lexer.token lexbuf in close_in ic;
    
    (* Affichage des constantes du programme *)
    Print_consts.print_consts ast;
    (* Vérification du respect des modes, des types et de la portée des variables *)
    if not (Check_modes.check_modes ast) || not (Check_scope.check_scope ast) || not (Check_scope.check_scope ast) then
      exit 1;
      
    exit 0
  with
  | Lexer.Error msg ->
      close_in ic;
      Printf.eprintf "Erreur lexicale : %s\n" msg;
      exit 1
  | Parsing.Parse_error ->
      close_in ic;
      Printf.eprintf "Erreur de syntaxe à la ligne %d\n" lexbuf.Lexing.lex_curr_p.pos_lnum;
      exit 1