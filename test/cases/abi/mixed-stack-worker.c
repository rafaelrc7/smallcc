int check_stack(long a, double x0, long b, double x1, long c, double x2,
                long d, double x3, long e, double x4, long f, double x5,
                double x6, double x7, double x8, long g) {
    if (a != 11 || b != 12 || c != 13 || d != 14 || e != 15 || f != 16)
        return 1;
    if (x0 != 0.5 || x1 != 1.5 || x2 != 2.5 || x3 != 3.5 ||
        x4 != 4.5 || x5 != 5.5 || x6 != 6.5 || x7 != 7.5)
        return 2;
    return x8 != -8.25 || g != 4294967317L;
}
