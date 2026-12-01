struct Sample {
    int count;
    double reading;
};

struct Sample adjust(struct Sample input, int delta) {
    input.count += delta;
    input.reading += 0.5;
    return input;
}
