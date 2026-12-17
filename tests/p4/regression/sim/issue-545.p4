#include <core.p4>
#include <v1model.p4>
header h_t { bit<8> k; bit<8> r_added; bit<8> r_const; }
struct headers_t { h_t h; }
struct meta_t { }
parser prs(packet_in pkt, out headers_t hdr, inout meta_t meta, inout standard_metadata_t std) {
    state start { pkt.extract(hdr.h); transition accept; }
}
control vfy(inout headers_t hdr, inout meta_t meta) { apply { } }
control ingress(inout headers_t hdr, inout meta_t meta, inout standard_metadata_t std) {
    action set_added(bit<8> v) { hdr.h.r_added = v; }
    action set_const(bit<8> v) { hdr.h.r_const = v; }
    // Entries added by the control plane, without priorities
    table t_added {
        key = { hdr.h.k : lpm @name("k"); }
        actions = { set_added; }
        default_action = set_added(0);
    }
    // The longest prefix wins whatever largest_priority_wins says
    table t_const {
        key = { hdr.h.k : lpm; }
        actions = { set_const; }
        default_action = set_const(0);
        largest_priority_wins = false;
        const entries = {
            8w0xA0 &&& 8w0xF0 : set_const(4);
            8w0xAB &&& 8w0xFF : set_const(8);
        }
    }
    apply {
        t_added.apply();
        t_const.apply();
        std.egress_spec = 1;
    }
}
control egress(inout headers_t hdr, inout meta_t meta, inout standard_metadata_t std) { apply { } }
control cmp(inout headers_t hdr, inout meta_t meta) { apply { } }
control dep(packet_out pkt, in headers_t hdr) { apply { pkt.emit(hdr.h); } }
V1Switch(prs(), vfy(), ingress(), egress(), cmp(), dep()) main;
