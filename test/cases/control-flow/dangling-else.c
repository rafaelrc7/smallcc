int choose(int outer, int inner) {
    if (outer)
        if (inner)
            return 1;
        else
            return 2;
    return 3;
}

int main(void) {
    return choose(0, 0) != 3 || choose(1, 0) != 2 || choose(1, 1) != 1;
}
