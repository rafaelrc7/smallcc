struct A { int value; };
struct B { int value; };
int main(void) {
    struct A first;
    struct B second = {1};
    first = second;
    return 0;
}
