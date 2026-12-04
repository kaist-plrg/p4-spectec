#include <core.p4>
#include <v1model.p4>

header Out { bit<8> a; bit<8> b; }
struct Headers { Out o; }
struct Metadata { }

parser P(packet_in b, out Headers hdr, inout Metadata meta,
         inout standard_metadata_t sm) {
    state start { transition accept; }
}
control V(inout Headers hdr, inout Metadata meta) { apply { } }
control I(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply {
        hdr.o.setValid();
        // max is the range size: [base, base + max - 1]
        hash(hdr.o.a, HashAlgorithm.identity, 8w1, { 8w0 }, 8w1);
        hash(hdr.o.b, HashAlgorithm.identity, 8w1, { 8w5 }, 8w3);
        sm.egress_spec = 9w1;
    }
}
control E(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply { }
}
control C(inout Headers hdr, inout Metadata meta) { apply { } }
control D(packet_out b, in Headers hdr) { apply { b.emit(hdr.o); } }
V1Switch(P(), V(), I(), E(), C(), D()) main;
