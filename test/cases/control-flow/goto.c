int main(void) {
    int value = 2;
    goto done;
    value = 99;
done:
    return value != 2;
}
