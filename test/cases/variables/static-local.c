int next(void) {
    static int value = 3;
    value += 2;
    return value;
}

int main(void) {
    next();
    next();
    return next();
}
