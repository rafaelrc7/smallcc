static int total = 9;

static void add(void) {
    extern int total;
    total += 4;
}

int main(void) {
    add();
    return total != 13;
}
