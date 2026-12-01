int main(void) {
    double zero = -0.0;
    return !(1.0 / zero < 0.0) || zero != 0.0;
}
