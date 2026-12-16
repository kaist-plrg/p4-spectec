#include <core.p4>
#include <v1model.p4>
header eth_t { bit<48> dst; bit<48> src; bit<16> ty; }
struct headers_t { eth_t eth; }
struct meta_t { }
extern E {
    E();
    abstract bit<16> m();
    abstract bit<16> read(register<bit<16>> r);
}
E() e_top = {
    bit<16> m() { return this.read(register<bit<16>>(1)); }
    bit<16> read(register<bit<16>> r) {
        bit<16> v;
        r.read(v, 0);
        return v;
    }
};
parser prs(packet_in pkt, out headers_t hdr, inout meta_t meta, inout standard_metadata_t std) {
    state start { pkt.extract(hdr.eth); transition accept; }
}
control vfy(inout headers_t hdr, inout meta_t meta) { apply { } }
control ingress(inout headers_t hdr, inout meta_t meta, inout standard_metadata_t std) {
    E() e_local = {
        bit<16> m() { return this.read(register<bit<16>>(1)); }
        bit<16> read(register<bit<16>> r) {
            bit<16> v;
            r.read(v, 0);
            return v;
        }
    };
    apply {
        hdr.eth.ty = e_top.m() + e_local.m();
        std.egress_spec = 1;
    }
}
control egress(inout headers_t hdr, inout meta_t meta, inout standard_metadata_t std) { apply { } }
control cmp(inout headers_t hdr, inout meta_t meta) { apply { } }
control dep(packet_out pkt, in headers_t hdr) { apply { pkt.emit(hdr.eth); } }
V1Switch(prs(), vfy(), ingress(), egress(), cmp(), dep()) main;
