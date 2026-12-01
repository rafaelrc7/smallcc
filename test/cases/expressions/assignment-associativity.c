int main(void) {
    int left = 1;
    int right = 2;
    int value = (left = right = 23);
    return value != 23 || left != 23 || right != 23;
}
