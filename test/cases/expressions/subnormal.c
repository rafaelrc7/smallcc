int main(void) {
    double tiny = 4.9406564584124654e-324;
    return !(tiny > 0.0) || tiny + tiny <= tiny;
}
