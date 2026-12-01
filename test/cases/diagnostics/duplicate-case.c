int main(void) {
    unsigned int selector = 0u;
    switch (selector) {
    case -1: return 1;
    case 4294967295u: return 2;
    }
    return 0;
}
