#include <core.p4>
#include <v1model.p4>

struct Headers {}
struct Metadata {}

parser P(packet_in packet, out Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    state start { transition accept; }
}
control V(inout Headers hdr, inout Metadata meta) { apply {} }
control I(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply {
        if (sm.ingress_port == 9w0) { sm.egress_spec = 9w3; }
        else { sm.egress_spec = ~sm.ingress_port - 9w509; }
    }
}
control E(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) { apply {} }
control C(inout Headers hdr, inout Metadata meta) { apply {} }
control D(packet_out packet, in Headers hdr) { apply {} }

V1Switch(P(), V(), I(), E(), C(), D()) main;
