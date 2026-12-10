import language.experimental.captureChecking

class File:
  def use(): Unit = ()

// The capture set of a polymorphic function type must be taken into account
// when comparing it with another polymorphic function type.

def leakC(f: File^): () -> Unit =
  val pf: [C^] -> () ->{f} Unit = [C^] => () => f.use()   // error
  () => pf[{}]()

def leakT(f: File^): () -> Unit =
  val pf: [T] -> () ->{f} Unit = [T] => () => f.use()     // error
  () => pf[Int]()

def polyC(f: File^, pf: ([C^] -> () -> Unit)^{f}): [C^] -> () -> Unit = pf   // error
def polyT(f: File^, pf: ([T] -> () -> Unit)^{f}): [T] -> () -> Unit = pf     // error

def polyNested(f: File^, pf: ([T] -> () -> Unit)^{f}): List[[T] -> () -> Unit] = List(pf)   // error

// Monomorphic analogues, which were already rejected
def mono(f: File^, g: (() -> () -> Unit)^{f}): () -> () -> Unit = g   // error
