int main(void) {
    int value = 4;
    int *address = &value;
    *address = 29;
    return value;
}
