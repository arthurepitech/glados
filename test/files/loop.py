# Test des boucles simples
print("=== Test Basic Loops ===")

# Initialisation de variables
x = 5
print("Initial x:", x)

# Boucle while simple avec décrémentation
while x > 0:
    print("Current x:", x)
    x = x - 1

# Test avec une somme
print("\n=== Test Loop with Sum ===")
sum = 0
count = 3

while count > 0:
    sum = sum + count
    count = count - 1
print("Final sum:", sum)

# Test avec une liste
print("\n=== Test Loop with List ===")
numbers = [1, 2, 3]
index = 0
total = 0

while index < 3:
    total = total + numbers[index]
    index = index + 1
print("List sum:", total)

# Test avec une chaîne
print("\n=== Test Loop with String ===")
text = "ABC"
pos = 0
result = ""

while pos < 3:
    result = result + text[pos]
    pos = pos + 1
print("String result:", result)

# Exemple de boucle while
i = 0
while i < 5:
    print(i)
    i = i + 1
