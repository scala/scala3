import language.experimental.captureChecking
object Thunk:
  private val impl1 = ((x: Any) => x).asInstanceOf[Any => Function0[Any]]
  private val impl2 = ((x: Any) => x).asInstanceOf[(=> Any) -> Function0[Any]]
  private val impl3: (=> Any) => Function0[Any] = ((x: Any) => x).asInstanceOf[(=> Any) => Function0[Any]]
  val f: (=> Any) => Function0[Any] = ???
  private val impl4 = f
