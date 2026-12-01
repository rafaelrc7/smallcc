int main(void) {
    int negative = -40;
    unsigned int bits = 2147483648u;
    return (negative >> 2u) != -10 || (bits >> 30) != 2u;
}
