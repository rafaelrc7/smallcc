int main(void) {
    char local[2] = "ox";
    static char saved[2] = "go";
    return local[0] != 'o' || local[1] != 'x' ||
           saved[0] != 'g' || saved[1] != 'o';
}
