#!/usr/bin/env bash

# On se place à la racine du projet, d'où qu'on lance le script
cd "$(dirname "$0")/.." || exit 1

PROG="./little_ada"
DIR_OK="tests/exemples/OK"
DIR_KO="tests/exemples/KO"

# Vérification de l'existence de l'exécutable
if [[ ! -x "$PROG" ]]; then
    echo "Erreur : l'exécutable '$PROG' est introuvable ou non exécutable."
    exit 1
fi

total=0
passed=0
failed=0
failed_files=()

run_test() {
    local file="$1"
    local expected_code="$2"

    ((total++))
    echo "----------------------------------------"
    echo "Test #$total | Fichier : $file"

    # Lancement du programme (on redirige la sortie standard/erreur vers /dev/null
    # pour garder l'affichage propre ; retire "> /dev/null 2>&1" si tu veux voir les logs du compilateur)
    "$PROG" "$file" # > /dev/null 2>&1
    local status=$?

    if [[ $status -eq $expected_code ]]; then
        echo "Résultat : SUCCÈS (code de retour : $status)"
        ((passed++))
    else
        echo "Résultat : ÉCHEC (attendu : $expected_code, obtenu : $status)"
        ((failed++))
        failed_files+=("$file (attendu: $expected_code, obtenu: $status)")
    fi
}

# Exécution des tests OK (code attendu : 0)
if [[ -d "$DIR_OK" ]]; then
    for file in "$DIR_OK"/*; do
        [[ -f "$file" ]] && run_test "$file" 0
    done
else
    echo "Attention : dossier '$DIR_OK' introuvable."
fi

# Exécution des tests KO (code attendu : 1)
if [[ -d "$DIR_KO" ]]; then
    for file in "$DIR_KO"/*; do
        [[ -f "$file" ]] && run_test "$file" 1
    done
else
    echo "Attention : dossier '$DIR_KO' introuvable."
fi

# Bilan final
echo "========================================"
echo "BILAN DES TESTS"
echo "Total   : $total"
echo "Réussis : $passed"
echo "Échoués : $failed"

if [[ $failed -gt 0 ]]; then
    echo ""
    echo "Fichiers en échec :"
    for f in "${failed_files[@]}"; do
        echo "  - $f"
    done
    exit 1
fi

exit 0