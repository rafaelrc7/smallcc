int marker = 13;
int *slots[3] = {&marker};

int main(void) {
    return *slots[0] != 13 || slots[1] != 0 || slots[2] != 0;
}
