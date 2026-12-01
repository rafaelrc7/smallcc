struct Bytes {
    unsigned char first;
    unsigned char second;
    unsigned char third;
};

struct Bytes rotate(struct Bytes input);

int main(void) {
    struct Bytes input = { 231, 14, 164 };
    struct Bytes result = rotate(input);
    return result.first != 164 || result.second != 231 || result.third != 16;
}
