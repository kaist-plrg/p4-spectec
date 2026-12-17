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
        // Typing erases a satisfied assertion; it has no runtime implementation.
        static_assert<>(true);
        accept = true;
    }
}

ebpfFilter<Headers>(TestParser(), TestFilter()) main;
