#include "./test/testsecond.c"

int main() {
    printf("Hello from main!\n");
    print_string("Testing includes...\n");
    print_number(42);
    printf("Sum: %d\n", add(10, 20));
    return 0;
}