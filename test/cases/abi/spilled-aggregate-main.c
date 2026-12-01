struct Reading {
    double sample;
    long ticks;
};

int check_reading(long a, long b, long c, long d, long e, long f,
                  struct Reading reading, double next);

int main(void) {
    struct Reading reading = { 2.75, 91 };
    return check_reading(11, 12, 13, 14, 15, 16, reading, -6.5);
}
