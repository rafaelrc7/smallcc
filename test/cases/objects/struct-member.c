struct Point {
    int x;
    int y;
};

int main(void) {
    struct Point point = {6, 10};
    struct Point *address = &point;
    address->y = 37;
    if (point.x != 6)
        return 1;
    return point.y;
}
