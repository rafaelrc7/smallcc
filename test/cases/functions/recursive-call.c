int total(int n) {
    if (!n)
        return 0;
    int saved = n * 2;
    return total(n - 1) + saved;
}

int main(void) {
    return total(4) != 20;
}
