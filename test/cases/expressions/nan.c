int main(void) {
    double zero = 0.0;
    double value = zero / zero;
    return value == value || value < 1.0 || value >= 1.0 || !value;
}
