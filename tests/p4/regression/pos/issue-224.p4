#include <core.p4>

extern R {
    R();
    bit<8> get();
}

extern W {
    W(R r);
    bit<8> get();
}

extern void use(R r);

action top() {
    use(R());                              // top-level action body
}

bit<8> fn() {
    return R().get();                      // function body
}

header h_t { bit<8> f; }
struct headers_t { h_t h; }

parser P(packet_in pkt, out headers_t hdr) {
    bit<8> v = R().get();                  // parser local variable initializer
    state start {
        pkt.extract(hdr.h);
        hdr.h.f = R().get();               // assignment right-hand side
        if (hdr.h.f == 0) hdr.h.f = R().get();    // unbraced branch
        transition select(R().get()) {     // select expression
            0: accept;
            default: next;
        }
    }
    state next {
        bit<8> w = W(R()).get();           // nested constructor call
        transition accept;
    }
}

control C(inout headers_t hdr) {
    bit<8> x = R().get();                  // control local variable initializer
    action a() {
        hdr.h.f = R().get();               // action body
    }
    action b(in bit<8> v) {
        hdr.h.f = v;
    }
    action c(bit<8> v) {
        hdr.h.f = v;
    }
    table t {
        key = { R().get(): exact; }        // table key
        actions = { b(R().get()); c; }     // action list argument
        default_action = c(R().get());     // default action argument
    }
    table u {
        key = { hdr.h.f: exact; }
        actions = { c; }
        const entries = {
            1: c(R().get());               // entry action argument
        }
    }
    apply {
        use(R());                          // run-time argument
        bit<8>[2] arr;
        arr[R().get()] = 1;                // lvalue index
        const bit<8> n = 1;
        if (hdr.h.f == n) use(R());        // unbraced branch
        t.apply();
        u.apply();
        top();
        hdr.h.f = fn();
        bit<8> y = R().get();              // block variable initializer
        if (R().get() == 0) {              // if condition
            a();
        }
        hdr.h.f = x + y + R().get();       // operand of an expression
        for (bit<8> i = R().get(); i < 4; i = i + R().get()) { }    // for initializer and update
        switch (R().get()) {               // switch expression
            0: { hdr.h.f = R().get(); }    // switch case
        }
    }
}

parser PT(packet_in pkt, out headers_t hdr);
control CT(inout headers_t hdr);
package Top(PT p, CT c);

Top(P(), C()) main;
