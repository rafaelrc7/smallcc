struct Triple {
    long first;
    long second;
    long third;
};

struct Triple permute(struct Triple input, long addition);

int main(void) {
    struct Triple input = {2, 8, 17};
    struct Triple result = permute(input, 4);
    return result.first != 17 || result.second != 6 || result.third != 8;
}
