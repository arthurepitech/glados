# Test des erreurs de syntaxe
def test_syntax():
    # Parenthèse manquante
    print("Hello"

    # Indentation incorrecte
   print("Bad indent")

    # Nom de variable invalide
    1variable = 42

# Test des erreurs de division par zéro
def test_division_by_zero():
    a = 10
    b = 0
    c = a / b  # Division par zéro
    d = a // b  # Division entière par zéro

# Test des erreurs de type
def test_type_errors():
    # Addition invalide entre types incompatibles
    result = "hello" + 42
    
    # Multiplication invalide
    result2 = [1, 2, 3] * "2"
    
    # Comparaison invalide
    if "abc" > 42:
        print("This should fail")

# Test des erreurs de variables non définies
def test_undefined_vars():
    # Variable non définie
    print(undefined_var)
    
    # Appel de fonction non définie
    unknown_function()

# Test des erreurs d'appel de fonction
def test_function_calls():
    def greet(name):
        print(f"Hello {name}")
    
    # Mauvais nombre d'arguments
    greet()  # Manque un argument
    greet("Alice", "Bob")  # Trop d'arguments

# Test des erreurs d'indexation
def test_index_errors():
    lst = [1, 2, 3]
    # Index hors limites
    print(lst[5])
    
    # Index négatif invalide
    print(lst[-10])

# Test des erreurs d'attribut
def test_attribute_errors():
    x = 42
    # Accès à un attribut inexistant
    print(x.length)

# Test des erreurs de conversion
def test_conversion_errors():
    # Conversion de string invalide en int
    int("not a number")
    
    # Conversion de string invalide en float
    float("invalid")

# Test des erreurs de portée
def test_scope_errors():
    def outer():
        x = 1
        def inner():
            # Modification d'une variable non locale sans déclaration
            x += 1
        inner()
    outer()

# Test des erreurs d'assertion
def test_assertions():
    x = 5
    assert x == 10, "x should be 10"

# Exécution des tests
if __name__ == "__main__":
    print("=== Testing Syntax Errors ===")
    test_syntax()
    
    print("\n=== Testing Division by Zero ===")
    test_division_by_zero()
    
    print("\n=== Testing Type Errors ===")
    test_type_errors()
    
    print("\n=== Testing Undefined Variables ===")
    test_undefined_vars()
    
    print("\n=== Testing Function Call Errors ===")
    test_function_calls()
    
    print("\n=== Testing Index Errors ===")
    test_index_errors()
    
    print("\n=== Testing Attribute Errors ===")
    test_attribute_errors()
    
    print("\n=== Testing Conversion Errors ===")
    test_conversion_errors()
    
    print("\n=== Testing Scope Errors ===")
    test_scope_errors()
    
    print("\n=== Testing Assertions ===")
    test_assertions() 