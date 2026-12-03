#include <core.p4>
#include <v1model.p4>

const bool probe = true;
extern Probe {
    Probe(bit<8> probe);
    abstract bit<9> f();
}
Probe(8w1) p = {
    bit<9> f() {
        if (probe) { return 9w2; }
        return 9w3;
    }
};

header ByteHeader { bit<8> value; }
struct Headers { ByteHeader h; }
struct Metadata { bit<8> value; }

parser P(packet_in b, out Headers hdr, inout Metadata meta,
         inout standard_metadata_t sm) {
    state start { transition accept; }
}
control V(inout Headers hdr, inout Metadata meta) { apply { } }
control I(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply { sm.egress_spec = p.f(); }
}
control E(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply { }
}
control C(inout Headers hdr, inout Metadata meta) { apply { } }
control D(packet_out b, in Headers hdr) { apply { } }
V1Switch(P(), V(), I(), E(), C(), D()) main;
