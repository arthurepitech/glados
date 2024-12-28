#!/bin/bash

# Couleurs pour la sortie
RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m'

echo "Running HLint..."
has_hlint_errors=false
for file in $(find . -name "*.hs" -not -path "./.stack-work/*"); do
    if ! hlint "$file"; then
        has_hlint_errors=true
    fi
done

echo -e "\nRunning Stylish-Haskell..."
has_style_errors=false
for file in $(find . -name "*.hs" -not -path "./.stack-work/*"); do
    if ! stylish-haskell -i "$file"; then
        echo -e "${RED}Error formatting $file${NC}"
        has_style_errors=true
    fi
done

# Vérifier s'il y a des changements après stylish-haskell
if [ -n "$(git diff)" ]; then
    echo -e "${RED}Some files need formatting. Changes have been made.${NC}"
    git diff
    exit 1
fi

if [ "$has_hlint_errors" = true ] || [ "$has_style_errors" = true ]; then
    echo -e "${RED}Lint check failed${NC}"
    exit 1
else
    echo -e "${GREEN}All checks passed${NC}"
fi 