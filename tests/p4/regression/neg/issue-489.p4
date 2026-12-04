const bit<32> cap = 32w1;
extern Leaf { Leaf(bit<32> n); }
extern Wrapper { Wrapper(); abstract void f(); }
control C();
package Top(C c);
control Pipe() {
    Wrapper() w = {
        Leaf(32w2) cap;
        Leaf(cap + 32w1) child;
        void f() {}
    };
    apply {}
}
Top(Pipe()) main;
