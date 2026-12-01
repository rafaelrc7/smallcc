int main(void) {
    int table[2][3] = {{8}, {11, 19,}};
    int (*row)[3] = &table[0];
    return sizeof(int (*)[3]) != sizeof row ||
           row[1][1] != 19 || row[1][2] != 0;
}
