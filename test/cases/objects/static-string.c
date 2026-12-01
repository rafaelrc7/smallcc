static char *word = "ab" "\t" "c";

int main(void) {
    return word[1] != 'b' || word[2] != '\t' ||
           word[3] != 'c' || word[4] != 0;
}
