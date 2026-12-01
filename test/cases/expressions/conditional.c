int main(void) {
    int value = 2;
    int result = value == 2 ? (value += 3) : (value = 20);
    return result != 5 || value != 5;
}
