int puts(char *text);

int main(void) {
    char *text = "north\t" "star\\end";
    return puts(text) < 0;
}
