control C() {
    C() child;
    apply { }
}

control CProto();
package Top(CProto c);
Top(C()) main;
