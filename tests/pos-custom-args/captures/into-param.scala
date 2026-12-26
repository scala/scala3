import language.experimental.captureChecking
import Conversion.into

class Parser[+T](val parse: String => T)

// Setup installs new infos for `q` in both cases. `into` has to be suppressed
// in them, so that `parse` can be selected.
def byName[U](q: => into[Parser[U]], s: String): U = q.parse(s)
def capturing[U](q: into[Parser[U]^], s: String): U = q.parse(s)
