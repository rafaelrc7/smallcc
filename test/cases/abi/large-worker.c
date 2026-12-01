struct Triple {
    long first;
    long second;
    long third;
};

struct Triple permute(struct Triple input, long addition) {
    struct Triple result = {input.third, input.first + addition, input.second};
    return result;
}
