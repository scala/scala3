import caps.*

trait Buf extends Mutable:
  update def add(x: Int): Unit

trait Chan extends SharedCapability

// The restriction follows the classifier of the pattern type: a Chan keeps
// only xs.only[SharedCapability], which is not covered by xs.only[Unscoped]
def otherClassifier(xs: AnyRef^): Chan^{xs.only[Unscoped]} = xs match
  case b: Chan => b // error: b only keeps xs' SharedCapabilities since Chan is classified as a SharedCapability
  case _ => ???

// A pattern type without a classifier does not restrict xs
def noClassifier(xs: AnyRef^): AnyRef^{xs.only[Unscoped]} = xs match
  case b: Object => b // error: b keeps all the capabilities of xs

// Without a type test, xs cannot be restricted
def noTypeTest(xs: AnyRef^): AnyRef^{xs.only[Unscoped]} = xs // error

// The binder still captures xs
def escape(xs: AnyRef^): () -> Unit = xs match
  case b: Buf => () => b.add(1) // error
  case _ => () => ()
