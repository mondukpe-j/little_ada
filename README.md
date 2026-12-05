# little_ada

Analyseurs syntaxique et sémantique pour Little Ada, un sous-langage d'Ada
(projet de compilation, ensIIE).

Le programme lit un fichier Little Ada, construit son arbre de syntaxe
abstraite (AST), affiche les constantes qu'il contient, puis vérifie les
modes, la portée des noms et les types.

## Prérequis

- OCaml avec `ocamlc`, `ocamllex` et `ocamlyacc` (testé avec OCaml 5.4.0 et 5.5.2)
- `make`
- `bash`, pour lancer les tests

## Compilation

```sh
make          # crée l'exécutable little_ada à la racine
make clean    # supprime les fichiers générés
```

## Utilisation

```sh
./little_ada fichier.ada
```

- Les constantes du programme sont affichées sur la sortie standard, une
  par ligne.
- Les erreurs (lexicales, de syntaxe, de modes, de portée, de types) et les
  avertissements de domaine sont affichés sur la sortie d'erreur.
- Code de retour : `0` si le programme est correct, `1` en cas d'erreur.
  Un avertissement seul ne change pas le code de retour.

## Tests

```sh
make test       # lance tous les exemples de tests/exemples (OK et KO)
make test_env   # lance les tests du module Environnement
```

Les fichiers de `tests/exemples/OK` doivent être acceptés (code `0`), ceux
de `tests/exemples/KO` refusés (code `1`). Le résultat attendu pour chaque
fichier KO est donné dans `tests/exemples/README.md`.

## Organisation

```
src/
  ast.ml              l'arbre de syntaxe abstraite
  lexer.mll           l'analyseur lexical
  parser.mly          l'analyseur syntaxique
  print_consts.ml     l'affichage des constantes
  environnement.ml    l'environnement commun aux trois vérifications
  check_modes.ml      la vérification des modes
  check_scope.ml      la vérification de la portée
  check_types.ml      la vérification des types
  main.ml             le programme principal
tests/
  run_tests.sh            lance l'exécutable sur tous les exemples
  test_environnement.ml   tests du module Environnement
  exemples/OK, exemples/KO   les exemples fournis
makefile
```
