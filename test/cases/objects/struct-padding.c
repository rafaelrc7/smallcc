struct Record {
    char flag;
    long amount;
};

int main(void) {
    struct Record value;
    return sizeof(struct Record) != 16 ||
           (unsigned long)&value.amount != (unsigned long)&value + 8ul;
}
