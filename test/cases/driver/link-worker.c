int shared;
static int local = 9;

int update(void) {
    shared += 3;
    return shared + local;
}
