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
    let ast = Parser.s Lexer.decoupe lexbuf in close_in ic;
    
    (* Affichage des constantes du programme *)
    Print_consts.print_consts ast;
    (* Vérification du respect des modes, des types et de la portée des variables *)
    if not (Check_modes.check_modes ast) then begin
      print_string "Erreur : constante redéfinie";
      exit 1
    end;
    if not (Check_scope.check_scope ast) then begin
      print_string "Erreur de portée";
      exit 1;
    end;
    if not (Check_types.check_types ast) then begin
      print_string "Erreur de type";
      exit 1;
    end;

    exit 0
  with
  | Failure msg ->
      close_in ic;
      Printf.eprintf "Erreur lexicale : %s\n" msg;
      exit 1
  | Parsing.Parse_error ->
      close_in ic;
      Printf.eprintf "Erreur de syntaxe à la ligne %d\n" lexbuf.Lexing.lex_curr_p.pos_lnum;
      exit 1