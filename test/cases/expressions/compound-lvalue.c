int main(void) {
    int values[2] = {5, 12};
    int index = 0;
    values[index++] *= 2;
    return index != 1 || values[0] != 10 || values[1] != 12;
}
