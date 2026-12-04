package ext

extension (s/*<-ext::RightAssociativeExtension$package.`:*:`().(s)*/: String/*->scala::Predef.String#*/)
  def :*:/*<-ext::RightAssociativeExtension$package.`:*:`().*/ (i/*<-ext::RightAssociativeExtension$package.`:*:`().(i)*/: Int/*->scala::Int#*/): (String/*->scala::Predef.String#*/, Int/*->scala::Int#*/) = (s/*->ext::RightAssociativeExtension$package.`:*:`().(s)*/, i/*->ext::RightAssociativeExtension$package.`:*:`().(i)*/)

val b/*<-ext::RightAssociativeExtension$package.b.*/ = "foo" :*:/*->ext::RightAssociativeExtension$package.`:*:`().*/ 23

extension [A/*<-ext::RightAssociativeExtension$package.`+:`().[A]*/](a/*<-ext::RightAssociativeExtension$package.`+:`().(a)*/: A/*->ext::RightAssociativeExtension$package.`+:`().[A]*/)
  def +:/*<-ext::RightAssociativeExtension$package.`+:`().*/[B/*<-ext::RightAssociativeExtension$package.`+:`().[B]*/](l/*<-ext::RightAssociativeExtension$package.`+:`().(l)*/: List/*->scala::package.List#*/[B/*->ext::RightAssociativeExtension$package.`+:`().[B]*/]): List/*->scala::package.List#*/[B/*->ext::RightAssociativeExtension$package.`+:`().[B]*/] = ???/*->scala::Predef.`???`().*/

extension [A/*<-ext::RightAssociativeExtension$package.`%:`().[A]*/](using Ordering/*->scala::package.Ordering#*/[A/*->ext::RightAssociativeExtension$package.`%:`().[A]*/])(a/*<-ext::RightAssociativeExtension$package.`%:`().(a)*/: A/*->ext::RightAssociativeExtension$package.`%:`().[A]*/)(using Numeric/*->scala::package.Numeric#*/[A/*->ext::RightAssociativeExtension$package.`%:`().[A]*/])
  def %:/*<-ext::RightAssociativeExtension$package.`%:`().*/[E/*<-ext::RightAssociativeExtension$package.`%:`().[E]*/](e/*<-ext::RightAssociativeExtension$package.`%:`().(e)*/: E/*->ext::RightAssociativeExtension$package.`%:`().[E]*/)(g/*<-ext::RightAssociativeExtension$package.`%:`().(g)*/: Int/*->scala::Int#*/)(using DummyImplicit/*->scala::DummyImplicit#*/): Int/*->scala::Int#*/ = ???/*->scala::Predef.`???`().*/

extension (s/*<-ext::RightAssociativeExtension$package.`~:`().(s)*/: String/*->scala::Predef.String#*/)
  def ~:/*<-ext::RightAssociativeExtension$package.`~:`().*/[T/*<-ext::RightAssociativeExtension$package.`~:`().[T]*/]: Option/*->scala::Option#*/[T/*->ext::RightAssociativeExtension$package.`~:`().[T]*/] = ???/*->scala::Predef.`???`().*/
