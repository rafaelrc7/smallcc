int main(void) {
    int value = 5;
    {
        int value = 20;
        value = value - 2;
    }
    return value + 3;
}
