control C() {
    apply { }
}

control CProto();
package Top(CProto c);
Top(C()) main;
