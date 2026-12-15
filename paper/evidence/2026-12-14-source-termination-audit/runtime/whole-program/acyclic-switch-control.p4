control C() {
    apply {
        switch (32w0) {
            default: { }
        }
    }
}

control CProto();
package Top(CProto c);
Top(C()) main;
