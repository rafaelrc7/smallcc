int classify(int key) {
    int value = 0;
    switch (key) {
    case 2 + 2:
        value = 3;
    case 9:
        value += 5;
        break;
    default:
        value = 12;
    }
    return value;
}

int main(void) {
    return classify(4) != 8 || classify(9) != 5 || classify(0) != 12;
}
