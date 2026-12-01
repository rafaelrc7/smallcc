int main(void) {
    int index = 0;
    int total = 0;
    while (index < 4) {
        index++;
        if (index == 3)
            continue;
        total += index;
    }
    return total;
}
