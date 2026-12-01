int check_stack(long a, double x0, long b, double x1, long c, double x2,
                long d, double x3, long e, double x4, long f, double x5,
                double x6, double x7, double x8, long g);

int main(void) {
    return check_stack(11, 0.5, 12, 1.5, 13, 2.5, 14, 3.5, 15, 4.5,
                       16, 5.5, 6.5, 7.5, -8.25, 4294967317L);
}
