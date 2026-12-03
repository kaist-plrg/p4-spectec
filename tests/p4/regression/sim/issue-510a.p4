enum CounterType { packets, bytes, packets_and_bytes }

extern counter {
    counter(bit<32> size, CounterType type);
    abstract void count(in bit<32> index);
}

extern direct_counter {
    direct_counter(CounterType type);
    void count();
}

direct_counter(CounterType.packets) packet_in;
void touch() { packet_in.count(); }
#include <core.p4>
#define CounterType unused_CounterType
#define counter unused_counter
#define direct_counter unused_direct_counter
#include <v1model.p4>
#undef direct_counter
#undef counter
#undef CounterType

header ByteHeader { bit<8> value; }
struct Headers { ByteHeader h; }
struct Metadata { bit<8> value; }

parser P(packet_in b, out Headers hdr, inout Metadata meta,
         inout standard_metadata_t sm) {
    state start { transition accept; }
}
control V(inout Headers hdr, inout Metadata meta) { apply { } }
control I(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply {
        touch();
        sm.egress_spec = 9w1;
    }
}
control E(inout Headers hdr, inout Metadata meta, inout standard_metadata_t sm) {
    apply { }
}
control C(inout Headers hdr, inout Metadata meta) { apply { } }
control D(packet_out b, in Headers hdr) { apply { } }
V1Switch(P(), V(), I(), E(), C(), D()) main;
