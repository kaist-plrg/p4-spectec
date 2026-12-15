#include <core.p4>
#include <v1model.p4>
header eth_t { bit<48> dst; bit<48> src; bit<16> ty; }
struct headers_t { eth_t eth; }
struct meta_t { }
parser prs(packet_in pkt, out headers_t hdr, inout meta_t meta, inout standard_metadata_t std) {
    state start { pkt.extract(hdr.eth); transition accept; }
}
control Sub(inout headers_t hdr, register<bit<16>> r) {
    apply { r.read(hdr.eth.ty, 0); }
}
control ingress(inout headers_t hdr, inout meta_t meta, inout standard_metadata_t std) {
    Sub() sub;
    apply {
        const bit<32> n = 1;
        if (hdr.eth.ty == 0x0800)
            sub.apply(hdr, register<bit<16>>(n));    // block-local constant in an unbraced branch
        std.egress_spec = 1;
    }
}
control vfy(inout headers_t hdr, inout meta_t meta) { apply { } }
control egress(inout headers_t hdr, inout meta_t meta, inout standard_metadata_t std) { apply { } }
control cmp(inout headers_t hdr, inout meta_t meta) { apply { } }
control dep(packet_out pkt, in headers_t hdr) { apply { pkt.emit(hdr.eth); } }
V1Switch(prs(), vfy(), ingress(), egress(), cmp(), dep()) main;
