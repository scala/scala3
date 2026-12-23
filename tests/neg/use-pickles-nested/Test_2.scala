package test
import language.experimental.captureChecking

// The inferred use sets of the nested classes are read from TASTy.
// They give the same errors as when everything is compiled together.
class Test:
    // An instance of UsesInMethod captures Console
    def foo(o: Outer): o.UsesInMethod = o.UsesInMethod()                  // error
    def foo2(o: Outer): o.UsesInMethod^{Console} = o.UsesInMethod()
    // Creating an instance of UsesInConstructor uses Console
    def bar(o: Outer): o.UsesInConstructor = o.UsesInConstructor()        // error
    def baz(o: Outer): o.Pure = o.Pure()

class TestWithUses uses Console:
    def bar(o: Outer): o.UsesInConstructor = o.UsesInConstructor()
