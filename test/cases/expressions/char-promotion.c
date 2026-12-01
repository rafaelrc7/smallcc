int main(void) {
    unsigned char value = 192;
    value >>= 8;
    return value != 0;
}
