int counter;
int counter;

void update(void) {
    extern int counter;
    counter += 9;
}

int main(void) {
    if (counter != 0)
        return 1;
    update();
    return counter != 9;
}
