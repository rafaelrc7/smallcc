int main(void) {
    double overflow = 1e309;
    double zero = 0.0;
    return !(overflow > 1.7976931348623157e308) || overflow != 1.0 / zero;
}
