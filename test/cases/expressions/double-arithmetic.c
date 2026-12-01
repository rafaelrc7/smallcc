int main(void) {
    double value = 16777216.0;
    double result = (value + 1.0) * 2.0 / 4.0 - 8388608.0;
    return result != 0.5;
}
