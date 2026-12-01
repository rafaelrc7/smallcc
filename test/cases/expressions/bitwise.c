int main(void) {
    unsigned int flags = 10u;
    return (((flags ^ 3u) & 8u) | 1u) != 9u;
}
