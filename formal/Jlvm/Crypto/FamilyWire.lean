import Jlvm.Crypto.CurveWire
import Jlvm.Crypto.Family

namespace Jlvm.Crypto

/-- An operation's refusal, as its family writes it. -/
def CryptoRefusal.wire : CryptoRefusal → Value
  | .hash op r => r.wire op
  | .curve op r => r.wire op

end Jlvm.Crypto
