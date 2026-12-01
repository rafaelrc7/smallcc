int main(void) {
    long values[5];
    long *end = values + 5;
    return end - values != 5 || values - end != -5;
}
