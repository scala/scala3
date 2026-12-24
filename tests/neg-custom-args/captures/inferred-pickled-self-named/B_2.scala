package q
import p.*

class Sub(f: File^) extends Base(f)
class SubGen[B](f: File^) extends BaseGen[B](f)
class SubPure(f: File^) extends PureBase // error
