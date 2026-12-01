int main(void) {
    int sum = 0;
    for (int i = 0; i < 8; ++i) {
        if (i == 1)
            continue;
        if (i == 5)
            break;
        sum += i;
    }
    return sum != 9;
}
