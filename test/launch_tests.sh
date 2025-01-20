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
    
    # Test avec compilation
    echo -e "\n${GREEN}Running compiler:${NC}"
    output=$(./glados-compiler "test/files/$file" 2>&1)
    if [ $? -eq 0 ]; then
        echo -e "${GREEN}Compilation successful${NC}"
    else
        echo -e "${RED}Compilation failed:${NC}"
        echo "$output"
        return 1
    fi
    
    # Test avec la VM
    echo -e "\n${GREEN}Running VM:${NC}"
    output=$(./glados-vm "test/files/${file}c" 2>&1)
    if [ $? -eq 0 ]; then
        echo "$output"
    else
        echo -e "${RED}VM execution failed:${NC}"
        echo "$output"
        return 1
    fi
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
    "compiler_test.py"
    # "loop.py"
)

# Test de chaque fichier
for file in "${files[@]}"; do
    test_file "$file"
    if [ $? -ne 0 ]; then
        echo -e "${RED}Test failed for $file${NC}"
    fi
done