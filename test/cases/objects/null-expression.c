int main(void) {
    int value = 34;
    int *pointer = 9 - 9;
    if (pointer)
        return 1;
    pointer = 1 ? &value : 6 - 6;
    return *pointer != 34;
}
