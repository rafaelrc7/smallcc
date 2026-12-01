union Value {
    int number;
    long wide;
};

int main(void) {
    union Value value;
    return (void *)&value.number != (void *)&value.wide;
}
