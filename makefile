# Compilateur et outils
# -I src : les fichiers compilés (.cmi, .cmo) sont cherchés dans src/
SRC = src
OCAMLC = ocamlc -I $(SRC)
OCAMLLEX = ocamllex
OCAMLYACC = ocamlyacc
RM = rm -f

# Nom de l'exécutable généré (créé à la racine du projet)
EXEC = little_ada

# Liste des fichiers objets dans l'ordre strict de compilation (édition des liens)
OBJS = $(SRC)/ast.cmo \
       $(SRC)/environnement.cmo \
       $(SRC)/parser.cmo \
       $(SRC)/lexer.cmo \
       $(SRC)/print_consts.cmo \
       $(SRC)/check_modes.cmo \
       $(SRC)/check_scope.cmo \
       $(SRC)/check_types.cmo \
       $(SRC)/main.cmo

# Cible par défaut (lancée avec `make`)
all: $(EXEC)

# Édition des liens finale
$(EXEC): $(OBJS)
	$(OCAMLC) -o $(EXEC) $(OBJS)

# Génération du parser (crée parser.ml et parser.mli)
$(SRC)/parser.ml $(SRC)/parser.mli: $(SRC)/parser.mly $(SRC)/ast.cmo
	$(OCAMLYACC) $(SRC)/parser.mly

# Génération du lexer (crée lexer.ml)
$(SRC)/lexer.ml: $(SRC)/lexer.mll
	$(OCAMLLEX) $(SRC)/lexer.mll

# Compilation des interfaces (.mli -> .cmi)
$(SRC)/parser.cmi: $(SRC)/parser.mli $(SRC)/ast.cmo
	$(OCAMLC) -c $(SRC)/parser.mli

$(SRC)/print_consts.cmi: $(SRC)/print_consts.mli $(SRC)/ast.cmo
	$(OCAMLC) -c $(SRC)/print_consts.mli

$(SRC)/check_modes.cmi: $(SRC)/check_modes.mli $(SRC)/ast.cmo $(SRC)/environnement.cmo
	$(OCAMLC) -c $(SRC)/check_modes.mli

$(SRC)/check_scope.cmi: $(SRC)/check_scope.mli $(SRC)/ast.cmo $(SRC)/environnement.cmo
	$(OCAMLC) -c $(SRC)/check_scope.mli

$(SRC)/check_types.cmi: $(SRC)/check_types.mli $(SRC)/ast.cmo $(SRC)/environnement.cmo
	$(OCAMLC) -c $(SRC)/check_types.mli

# Compilation des implémentations (.ml -> .cmo)
$(SRC)/ast.cmo: $(SRC)/ast.ml
	$(OCAMLC) -c $(SRC)/ast.ml

$(SRC)/environnement.cmo: $(SRC)/environnement.ml $(SRC)/ast.cmo
	$(OCAMLC) -c $(SRC)/environnement.ml

$(SRC)/parser.cmo: $(SRC)/parser.ml $(SRC)/parser.cmi $(SRC)/ast.cmo
	$(OCAMLC) -c $(SRC)/parser.ml

$(SRC)/lexer.cmo: $(SRC)/lexer.ml $(SRC)/parser.cmi
	$(OCAMLC) -c $(SRC)/lexer.ml

$(SRC)/print_consts.cmo: $(SRC)/print_consts.ml $(SRC)/print_consts.cmi $(SRC)/ast.cmo
	$(OCAMLC) -c $(SRC)/print_consts.ml

$(SRC)/check_modes.cmo: $(SRC)/check_modes.ml $(SRC)/check_modes.cmi $(SRC)/ast.cmo $(SRC)/environnement.cmo
	$(OCAMLC) -c $(SRC)/check_modes.ml

$(SRC)/check_scope.cmo: $(SRC)/check_scope.ml $(SRC)/check_scope.cmi $(SRC)/ast.cmo $(SRC)/environnement.cmo
	$(OCAMLC) -c $(SRC)/check_scope.ml

$(SRC)/check_types.cmo: $(SRC)/check_types.ml $(SRC)/check_types.cmi $(SRC)/ast.cmo $(SRC)/environnement.cmo
	$(OCAMLC) -c $(SRC)/check_types.ml

$(SRC)/main.cmo: $(SRC)/main.ml $(SRC)/ast.cmo $(SRC)/parser.cmo $(SRC)/lexer.cmo $(SRC)/print_consts.cmo $(SRC)/check_modes.cmo $(SRC)/check_scope.cmo $(SRC)/check_types.cmo
	$(OCAMLC) -c $(SRC)/main.ml

# Tests : les exemples du prof (tests/exemples/OK et KO)
test: $(EXEC)
	bash tests/run_tests.sh

# Tests du module Environnement
test_env: $(SRC)/ast.cmo $(SRC)/environnement.cmo tests/test_environnement.ml
	$(OCAMLC) -o test_env $(SRC)/ast.cmo $(SRC)/environnement.cmo tests/test_environnement.ml
	./test_env

# Nettoyage des fichiers générés
clean:
	$(RM) $(SRC)/*.cmo $(SRC)/*.cmi $(SRC)/parser.ml $(SRC)/parser.mli $(SRC)/lexer.ml $(EXEC)
	$(RM) tests/*.cmo tests/*.cmi test_env

.PHONY: all clean test test_env
