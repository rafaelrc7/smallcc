int main(void) {
    double down = 9007199254740993.0;
    double up = 9007199254740995.0;
    return (unsigned long)down != 9007199254740992ul ||
           (unsigned long)up != 9007199254740996ul;
}
