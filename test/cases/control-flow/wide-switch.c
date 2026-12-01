int main(void) {
    unsigned long key = 4294967303ul;
    switch (key) {
    case 7:
        return 1;
    case 4294967303ul:
        return 0;
    default:
        return 2;
    }
}
