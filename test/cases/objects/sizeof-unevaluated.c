int main(void) {
    long count = 3;
    unsigned long size = sizeof(count++);
    return size != sizeof(long) || count != 3;
}
