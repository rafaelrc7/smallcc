int main(void) {
    int count = 0;
    for (int i = 0; i < 4; ++i) {
        switch (i) {
        case 1:
            continue;
        default:
            break;
        }
        count++;
    }
    return count != 3;
}
