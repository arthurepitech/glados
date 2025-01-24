# Test de récursion infinie
def recursive_function(n):
    return recursive_function(n + 1)

# Test de listes profondément imbriquées
deep_list = [1]
for i in range(1000):
    deep_list = [deep_list]

# Test d'appels de fonctions en chaîne
def f1(x): return f2(x)
def f2(x): return f3(x)
def f3(x): return f4(x)
def f4(x): return f5(x)
def f5(x): return f6(x)
def f6(x): return f7(x)
def f7(x): return f8(x)
def f8(x): return f9(x)
def f9(x): return f10(x)
def f10(x): return x

# Test d'expressions arithmétiques très longues
long_expression = "1"
for i in range(1000):
    long_expression += " + 1"

# Test de chaînes d'opérations binaires
result = 1
for i in range(1000):
    result = result + 1 * 2 / 3 ** 4 % 5

# Appel des fonctions qui devraient provoquer un overflow
recursive_function(0)
print(deep_list)
f1(42)
eval(long_expression)
print(result) 