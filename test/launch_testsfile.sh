#!/bin/bash

# Couleurs pour l'affichage
GREEN='\033[0;32m'
RED='\033[0;31m'
NC='\033[0m' # No Color

# Fonction pour tester un fichier
test_file() {
    local file=$1
    echo -e "\n${GREEN}=== Testing $file ===${NC}"
    
    # Test avec l'interpréteur
    echo -e "\n${GREEN}Running interpreter:${NC}"
    output=$(./glados-interpreter -python "test/files/$file" 2>&1)
    echo "$output"
    
    # Test avec compilation et VM
    # echo -e "\n${GREEN}Running compiled version:${NC}"
    # ./glados-compiler "test/files/$file"
    # output=$(./glados-vm "test/files/${file}c" 2>&1)
    # echo "$output"
}

# Liste des fichiers à tester
files=(
    "arithmetic.py"
    "basic.py"
    "functions.py"
    "lists.py"
    "simple.py"
    "strings.py"
    "test.py"
)

# Test de chaque fichier
for file in "${files[@]}"; do
    test_file "$file"
done