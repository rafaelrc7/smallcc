int main(void) {
    unsigned long value = 18446744073709551615ul;
    return (double)value != 18446744073709551616.0;
}
