struct Reading {
    double sample;
    long ticks;
};

int check_reading(long a, long b, long c, long d, long e, long f,
                  struct Reading reading, double next) {
    if (a != 11 || b != 12 || c != 13 || d != 14 || e != 15 || f != 16)
        return 1;
    if (reading.sample != 2.75 || reading.ticks != 91)
        return 2;
    return next != -6.5;
}
