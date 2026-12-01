int main(void) {
    int count = 9;
    int before = count--;
    int after = ++count;
    return before != 9 || after != 9 || count != 9;
}
