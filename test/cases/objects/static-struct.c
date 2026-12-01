struct Record {
    char marker;
    int values[2];
    long tail;
};

static struct Record record = {'Q', {27}};

int main(void) {
    return record.marker != 'Q' || record.values[0] != 27 ||
           record.values[1] != 0 || record.tail != 0;
}
