# Test des fonctions
print("=== Function Tests ===")

# Fonction simple
def greet(name):
    return name

print("Greeting Alice:", greet("Alice"))

# Fonction avec calcul simple
def multiply(a, b):
    return a * b

print("Multiply 2 * 3:", multiply(2, 3))

# Fonction avec addition
def add(a, b):
    return a + b

result = add(5, 3)
print("Add 5 + 3:", add(5, 3)) # 8
print("add(5, 3) =", result) # 8
print("Add 5 + 3:", add(5.5, 3.3)) # 8
print("Add 5 + 3:", add("hello", "word")) # 8



# Test avec variables
x = 10
y = 5
result = add(x, y)
print("Result 10 + 5:", result) # 15