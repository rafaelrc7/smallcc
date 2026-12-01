int visits;

void record(int amount) {
    visits += amount;
    return;
}

int main(void) {
    (void)record(4);
    0 ? record(30) : record(2);
    return visits != 6;
}
