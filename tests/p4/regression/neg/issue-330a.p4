#include <core.p4>
#include <ebpf_model.p4>

struct Headers {
    bit<8> tag;
}

parser TestParser(packet_in packet, out Headers headers) {
    state start {
        headers.tag = 0;
        transition accept;
    }
}

control TestFilter(inout Headers headers, out bool accept) {
    apply {
        // An explicit empty type-argument list must not skip the assertion check.
        static_assert<>(false);
        accept = true;
    }
}

ebpfFilter<Headers>(TestParser(), TestFilter()) main;
