package q
import caps.*
import p.*

def withFile[R](op: (f: File^) => R): R =
  val f = new File
  try op(f)
  finally f.closed = true

// Separate compilation: `MaybeHost.cov` and `MaybeHost.inv` must unpickle as `File^{a}`
// (not drop `@maybeCapability` to pure `File`). Without the fix, both files compile
// cleanly and running `q.Test` throws `RuntimeException: USE AFTER CLOSE`.
def test(h: MaybeHost^): Unit =
  val _: File^{h.a} = h.cov
  val _: File^{} = h.cov // error
  val _: File^{h.a} = h.inv
  val _: File^{} = h.inv // error

def testCrashCov(): Unit =
  val escaped: File = withFile: a => // error
    val h = new MaybeHost(a)
    h.cov
  escaped.read()

def testCrashInv(): Unit =
  val escaped: File = withFile: a => // error
    val h = new MaybeHost(a)
    h.inv
  escaped.read()

@main def Test(): Unit =
  testCrashCov()
  testCrashInv()
