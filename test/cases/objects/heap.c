void *malloc(unsigned long size);
void free(void *address);

int main(void) {
    void *memory = malloc(2 * sizeof(long));
    if (!memory)
        return 2;
    long *numbers = memory;
    numbers[0] = 15;
    numbers[1] = 29;
    int wrong = numbers[1] - numbers[0] != 14;
    free(memory);
    return wrong;
}
