extern int shared;
int update(void);

static int local = 3;

int main(void) {
    shared = 10;
    int result = update();
    return result + shared + local;
}
