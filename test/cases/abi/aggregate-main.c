struct Sample {
    int count;
    double reading;
};

struct Sample adjust(struct Sample input, int delta);

int main(void) {
    struct Sample input = {4, 2.75};
    struct Sample result = adjust(input, 6);
    return result.count != 10 || result.reading != 3.25;
}
