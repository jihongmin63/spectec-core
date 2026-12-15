control C() {
    apply {
        switch (32w0) {
            default: { C.apply(); }
        }
    }
}

control CProto();
package Top(CProto c);
Top(C()) main;
