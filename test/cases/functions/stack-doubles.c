double sum(double a, double b, double c, double d, double e,
           double f, double g, double h, double i) {
    return a + b + c + d + e + f + g + h + 2.0 * i;
}

int main(void) {
    return sum(1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0) != 54.0;
}
