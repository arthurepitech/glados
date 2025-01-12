// Programme principal
#include "testsecond.c"

int main() {
    // Tests de valeurs simples
    int result;
    result = 42;
    printf("%d\n", result);  // 42

    // Test de variables et opérations
    int x;
    x = 42;
    printf("%d\n", x);       // 42
    printf("%d\n", x + 10);  // 52
    printf("%d\n", 15 - 5);  // 10
    printf("%d\n", 4 * 5);   // 20
    printf("%d\n", 10 / 2);  // 5
    printf("%d\n", 10 / 3);  // 3
    printf("%d\n", 10 % 3);  // 1

    // Test de conditions
    if (1) {
        printf("%d\n", 1);
    } else {
        printf("%d\n", 2);
    }

    // Test de comparaisons
    printf("%d\n", 1 == 1);  // 1
    printf("%d\n", 1 != 2);  // 1
    printf("%d\n", 1 < 2);   // 1
    printf("%d\n", 2 > 1);   // 1
    printf("%d\n", 1 <= 1);  // 1
    printf("%d\n", 1 >= 1);  // 1

    // Test de logique booléenne
    printf("%d\n", 1 && 1);  // 1
    printf("%d\n", 1 || 0);  // 1
    printf("%d\n", !0);      // 1

    // Test de boucles
    int i;
    i = 0;
    while (i < 3) {
        printf("%d\n", i);
        i = i + 1;
    }

    // Test d'erreurs
    // printf("%d", 10 / 0);  // Erreur: division par zéro

    // print_string("Hello, World!");

    return 0;
} 