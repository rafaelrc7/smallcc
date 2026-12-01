struct Entry {
    int value;
};

int main(void) {
    struct Entry outer = {27};
    {
        struct Entry {
            long value;
        };
        struct Entry inner = {4294967321L};
        if (inner.value != 4294967321L || sizeof inner != 8)
            return 1;
    }
    return outer.value != 27 || sizeof outer != 4;
}
