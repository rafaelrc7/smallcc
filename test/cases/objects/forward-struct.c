struct Node;

int read_value(struct Node *node);

struct Node {
    long value;
    struct Node *next;
};

int read_value(struct Node *node) {
    return node->next->value != 51;
}

int main(void) {
    struct Node end = {51, 0};
    struct Node start = {7, &end};
    return read_value(&start);
}
