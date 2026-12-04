extern Leaf { Leaf(); }
extern Wrapper { Wrapper(); abstract void f(); }

Wrapper() first = {
    Leaf() inner;
    void f() {}
};
Wrapper() second = {
    Leaf() inner;
    void f() {}
};
