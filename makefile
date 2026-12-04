# Compilateur et outils
OCAMLC = ocamlc
OCAMLLEX = ocamllex
OCAMLYACC = ocamlyacc
RM = rm -f

# Nom de l'exécutable généré (tu peux le renommer si besoin)
EXEC = little_ada

# Liste des fichiers objets dans l'ordre strict de compilation (édition des liens)
OBJS = ast.cmo \
       environnement.cmo \
       parser.cmo \
       lexer.cmo \
       print_consts.cmo \
       check_modes.cmo \
       check_scope.cmo \
       check_types.cmo \
       main.cmo

# Cible par défaut (lancée avec `make`)
all: $(EXEC)

# Édition des liens finale
$(EXEC): $(OBJS)
	$(OCAMLC) -o $(EXEC) $(OBJS)

# Génération du parser (crée parser.ml et parser.mli)
parser.ml parser.mli: parser.mly ast.cmo
	$(OCAMLYACC) parser.mly

# Génération du lexer (crée lexer.ml)
lexer.ml: lexer.mll
	$(OCAMLLEX) lexer.mll

# Compilation des interfaces (.mli -> .cmi)
parser.cmi: parser.mli ast.cmo
	$(OCAMLC) -c parser.mli

print_consts.cmi: print_consts.mli ast.cmo
	$(OCAMLC) -c print_consts.mli

check_modes.cmi: check_modes.mli ast.cmo
	$(OCAMLC) -c check_modes.mli

check_scope.cmi: check_scope.mli ast.cmo environnement.cmo
	$(OCAMLC) -c check_scope.mli

check_types.cmi: check_types.mli ast.cmo environnement.cmo
	$(OCAMLC) -c check_types.mli

# Compilation des implémentations (.ml -> .cmo)
ast.cmo: ast.ml
	$(OCAMLC) -c ast.ml

environnement.cmo: environnement.ml ast.cmo
	$(OCAMLC) -c environnement.ml

parser.cmo: parser.ml parser.cmi ast.cmo
	$(OCAMLC) -c parser.ml

lexer.cmo: lexer.ml parser.cmi
	$(OCAMLC) -c lexer.ml

print_consts.cmo: print_consts.ml print_consts.cmi ast.cmo
	$(OCAMLC) -c print_consts.ml

check_modes.cmo: check_modes.ml check_modes.cmi ast.cmo
	$(OCAMLC) -c check_modes.ml

check_scope.cmo: check_scope.ml check_scope.cmi ast.cmo environnement.cmo
	$(OCAMLC) -c check_scope.ml

check_types.cmo: check_types.ml check_types.cmi ast.cmo environnement.cmo
	$(OCAMLC) -c check_types.ml

main.cmo: main.ml ast.cmo parser.cmo lexer.cmo print_consts.cmo check_modes.cmo check_scope.cmo check_types.cmo
	$(OCAMLC) -c main.ml

# Nettoyage des fichiers générés
clean:
	$(RM) *.cmo *.cmi parser.ml parser.mli lexer.ml $(EXEC)

.PHONY: all clean