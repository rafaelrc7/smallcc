int read_corner(int grid[2][3]) {
    return grid[1][0] + grid[0][2] + grid[1][2];
}

int main(void) {
    int grid[2][3] = {{1, 2}, {17}};
    return read_corner(grid) != 17;
}
