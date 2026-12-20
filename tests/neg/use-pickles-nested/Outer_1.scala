package test
import language.experimental.captureChecking

// The nested classes have no uses clauses, so their use sets are inferred
// and pickled. Only the toplevel class needs an explicit uses clause.
class Outer uses Console:
    class UsesInMethod:            // inferred: uses Console
        def hello() = Console.println()
    class UsesInConstructor:       // inferred: uses Console initially
        Console.println()
    class Pure:                    // inferred: empty use set
        def hello() = ()
