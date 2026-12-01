int sum(int a, int b, int c, int d, int e, int f, int g, int h) {
    return a + b + c + d + e + f + 2 * g + 3 * h;
}

int main(void) {
    return sum(1, 2, 3, 4, 5, 6, 7, 8) != 59;
}
