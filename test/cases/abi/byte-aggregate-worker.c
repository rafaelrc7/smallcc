struct Bytes {
    unsigned char first;
    unsigned char second;
    unsigned char third;
};

struct Bytes rotate(struct Bytes input) {
    struct Bytes result = { input.third, input.first, input.second + 2 };
    return result;
}
