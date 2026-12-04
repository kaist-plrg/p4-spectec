#include <core.p4>
#define update_checksum stock_update_checksum
#include <v1model.p4>
#undef update_checksum

extern void update_checksum<T,O>(in bool condition, in T data, @optional inout O checksum, HashAlgorithm algo);
const bit<8> checksum = 8w0;

struct H { bool unused; }
struct M { bit<8> result; }
parser P(packet_in p, out H h, inout M m, inout standard_metadata_t sm) {
    state start { transition accept; }
}
control V(inout H h, inout M m) { apply {} }
control I(inout H h, inout M m, inout standard_metadata_t sm) {
    apply {
        sm.egress_spec = 1;
    }
}
control E(inout H h, inout M m, inout standard_metadata_t sm) { apply {} }
control C(inout H h, inout M m) {
    apply { update_checksum<tuple<bit<8>>, bit<8>>(condition=true, data={8w9}, algo=HashAlgorithm.identity); }
}
control D(packet_out p, in H h) { apply { p.emit<bit<8>>(checksum); } }
V1Switch(P(), V(), I(), E(), C(), D()) main;
