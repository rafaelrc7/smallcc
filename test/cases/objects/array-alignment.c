static int first[5];
static int second[6];

int main(void) {
    int exact[4];
    int large[7];
    return (unsigned long)exact % 16ul != 0 ||
           (unsigned long)large % 16ul != 0 ||
           (unsigned long)first % 16ul != 0 ||
           (unsigned long)second % 16ul != 0;
}
