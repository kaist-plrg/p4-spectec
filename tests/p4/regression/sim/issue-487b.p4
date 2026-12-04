#include <core.p4>
#define digest stock_digest
#include <v1model.p4>
#undef digest

extern void digest<T>(@optional in bit<32> receiver, in T data);

struct Headers { }
struct Metadata { }

parser P(packet_in b, out Headers hdr, inout Metadata meta,
         inout standard_metadata_t sm) {
    state start { transition accept; }
}
control V(inout Headers hdr, inout Metadata meta) { apply { } }
control I(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply {
        digest<bit<8>>(data = 8w1);
        sm.egress_spec = 9w1;
    }
}
control E(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply { }
}
control C(inout Headers hdr, inout Metadata meta) { apply { } }
control D(packet_out b, in Headers hdr) { apply { } }
V1Switch(P(), V(), I(), E(), C(), D()) main;
