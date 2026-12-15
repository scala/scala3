//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// `T? <: T | Null` must not prevent the usual union rules,
// and must hold for all error types that are subtypes of `Null`.
def inject(x: String?): (String?) | Null = x
def nothingErr(x: String ? Nothing): String | Null = x
def viaMaybe(x: String ? Nothing): String? = x
def orNull(x: String?): String | Null = x
