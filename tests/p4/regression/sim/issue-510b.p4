#include <core.p4>
#include <v1model.p4>

const bit<9> meta = 9w1;
bit<9> port() { return meta; }

header ByteHeader { bit<8> value; }
struct Headers { ByteHeader h; }
struct Metadata { bit<8> value; }

parser P(packet_in b, out Headers hdr, inout Metadata m,
         inout standard_metadata_t sm) {
    state start { transition accept; }
}
control V(inout Headers hdr, inout Metadata m) { apply { } }
control I(inout Headers hdr, inout Metadata m, inout standard_metadata_t sm) {
    apply { sm.egress_spec = port(); }
}
control E(inout Headers hdr, inout Metadata m, inout standard_metadata_t sm) {
    apply { }
}
control C(inout Headers hdr, inout Metadata m) { apply { } }
control D(packet_out b, in Headers hdr) { apply { } }
V1Switch(P(), V(), I(), E(), C(), D()) main;
