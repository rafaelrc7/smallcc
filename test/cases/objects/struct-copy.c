struct Pair {
    long first;
    long second;
};

int main(void) {
    struct Pair source = {4, 21};
    struct Pair copy;
    copy = source;
    source.second = 99;
    return copy.first != 4 || copy.second != 21;
}
