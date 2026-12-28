case class Account(b: Balance, data: List[AnyRef])
case class Balance(acc: String, balance: AnyRef)

def namedInnerOnly(acc: Account) =
  val Account(Balance(acc = kind), data) = acc
  (kind, data)

def allNamed(acc: Account) =
  val Account(b = Balance(acc = kind), data = data) = acc
  (kind, data)

def namedOuterOnly(acc: Account) =
  val Account(b = Balance(kind, _), data = data) = acc
  (kind, data)

def inFor(accs: List[Account]) =
  for Account(Balance(acc = kind), data) <- accs yield (kind, data)

def inMatch(acc: Account) = acc match
  case Account(Balance(acc = kind), data) => (kind, data)
