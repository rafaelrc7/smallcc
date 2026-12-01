int main(void) {
    unsigned long value = 9223372036854775820ul;
    return value / 4ul != 2305843009213693955ul ||
           value % 7ul != 6ul;
}
