package xyz.kd5ujc.crypto.sigma

import java.nio.charset.StandardCharsets.US_ASCII

import cats.Functor
import cats.effect.std.SecureRandom
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.core.hash.{Blake2b256, Hasher}
import xyz.kd5ujc.models.{crypto_errors => wire}

import scodec.bits.ByteVector

/**
 * Proves a [[SigmaProp]] from secrets for some of its leaves (Ergo's prover steps; docs/specs/sigma.md):
 *
 *   1. mark each node real if the secrets satisfy it; keep exactly one real child under a real OR and exactly `k`
 *      under a real threshold, so every other subtree is simulated;
 *   2. give simulated subtrees random challenges (split down by XOR or by a random polynomial) and random responses,
 *      deriving their commitments backwards; give each real leaf a random nonce `r` and commitment `r·G`;
 *   3. hash the tree with every commitment into the root challenge, then push it down the real nodes: through an OR by
 *      XOR with the simulated siblings, through a threshold by the polynomial interpolating them;
 *   4. answer at each real leaf `z = r + e·w mod q`.
 *
 * Simulated and real transcripts are distributed alike (sigma.md section 7 bounds the difference), so the proof does
 * not reveal which branches were real. All randomness is derived from a fresh seed together with the ordered usable
 * secrets, the proposition and the message, each framed by its length or count: even under a repeated seed, another
 * message, proposition or list of usable secrets draws independent nonces but for a negligible chance (sigma.md section
 * 7), only a proof that repeats whole repeats one, and nothing is predictable from public data.
 */
object SigmaProver {

  /**
   * Why the prover refused (docs/specs/sigma.md section 7). It projects onto its generated wire view, `sigma-prover-error`
   * ([[Error.wireProjection]]); [[message]] renders it for presentation only.
   */
  enum Error {
    case InvalidProposition(cause: SigmaError)
    case InvalidChildren(cause: ChildPoint.Error)
    case UnsatisfiedProposition
    case InvalidChallengeLength(actual: Long)
    case MissingWitness(path: Vector[Int])
    case ExpectedRealNode(path: Vector[Int])
    case UnexpectedRealChild(index: Int)
    case InvalidRealChildCount(path: Vector[Int], expected: Int, actual: Int)

    def message: String = this match {
      case InvalidProposition(cause)                     => cause.message
      case InvalidChildren(cause)                        => cause.message
      case UnsatisfiedProposition                        => "the secrets do not satisfy the proposition"
      case InvalidChallengeLength(actual)                => s"expected ${Gf2_192.Size} challenge bytes, got $actual"
      case MissingWitness(path)                          => s"a real leaf at $path has no witness"
      case ExpectedRealNode(path)                        => s"a simulated node at $path reached real commitment construction"
      case UnexpectedRealChild(index)                    => s"simulated node child $index has no simulated challenge"
      case InvalidRealChildCount(path, expected, actual) => s"a real node at $path needs $expected real children, got $actual"
    }
  }

  object Error {

    /** The wire view of a refusal (conformance.md section 6). */
    given wireProjection: WireProjection[Error, wire.SigmaProverError] = {
      case InvalidProposition(cause) =>
        wire.SigmaProverError.InvalidProposition(WireProjection[SigmaError, wire.SigmaError].wire(cause))
      case InvalidChildren(ChildPoint.Error.TooManyChildren(actual, limit)) =>
        wire.SigmaProverError.InvalidChildren(actual.toLong, limit.toLong)
      case UnsatisfiedProposition         => wire.SigmaProverError.UnsatisfiedProposition
      case InvalidChallengeLength(actual) => wire.SigmaProverError.InvalidChallengeLength(Gf2_192.Size.toLong, actual)
      case MissingWitness(path)           => wire.SigmaProverError.MissingWitness(path)
      case ExpectedRealNode(path)         => wire.SigmaProverError.ExpectedRealNode(path)
      case UnexpectedRealChild(index)     => wire.SigmaProverError.UnexpectedRealChild(index)
      case InvalidRealChildCount(path, expected, actual) =>
        wire.SigmaProverError.InvalidRealChildCount(path, expected, actual)
    }
  }

  final case class Failure(error: Error) extends RuntimeException(error.message)

  private[sigma] final case class Challenge private (val field: Gf2_192) {
    def bytes: ByteVector = field.bytes
    def xor(other: Challenge): Challenge = Challenge.of(field + other.field)
  }

  private[sigma] object Challenge {
    def fromBytes(bytes: ByteVector): Either[Error, Challenge] =
      Gf2_192.fromBytes(bytes).map(of).toRight(Error.InvalidChallengeLength(bytes.size))

    def of(field: Gf2_192): Challenge = new Challenge(field)
  }

  import SigmaProp._

  private[sigma] object Invariants {
    def witness(path: Vector[Int], value: Option[BigInt]): Either[Error, BigInt] =
      value.toRight(Error.MissingWitness(path))

    def realNode(prop: Conjecture, path: Vector[Int], satisfied: Boolean, realChildren: Vector[Boolean]): Either[Error, Unit] = {
      val expected = prop match {
        case And(_)          => realChildren.size
        case Or(_)           => 1
        case Threshold(k, _) => k
      }
      val actual = realChildren.count(identity)
      Either.cond(satisfied, (), Error.ExpectedRealNode(path)) >>
      Either.cond(actual == expected, (), Error.InvalidRealChildCount(path, expected, actual))
    }

    def simulatedChallenge(index: Int, value: Option[Challenge]): Either[Error, Challenge] =
      value.toRight(Error.UnexpectedRealChild(index))
  }

  private val q = Secp256k1Group.Order
  private val hasher = Hasher[Blake2b256]

  /** Proves `prop` for `message` with the given secret scalars; fails when they do not satisfy the proposition. */
  def prove[F[_]: Functor](prop: SigmaProp, secrets: Vector[BigInt], message: ByteVector)(
    using R: SecureRandom[F]
  ): F[Either[Error, ByteVector]] =
    R.nextBytes(32).map(seed => proveWith(prop, secrets, message, ByteVector.view(seed)))

  // ---- randomness: a hash of the seed, the secrets, the statement, the message, and the node and purpose

  private final case class Coins(key: ByteVector) {
    private def bytes(path: Vector[Int], purpose: Int, block: Int): ByteVector =
      hasher.digest(key ++ ByteVector(purpose, block) ++ path.foldLeft(ByteVector.empty)((b, i) => b ++ ByteVector.fromInt(i))).bytes

    /** A uniform nonzero scalar: 64 bytes reduced mod q. */
    def scalar(path: Vector[Int], purpose: Int): BigInt =
      BigInt(1, (bytes(path, purpose, 0) ++ bytes(path, purpose, 1)).toArray).mod(q - 1) + 1

    def challenge(path: Vector[Int], purpose: Int): Either[Error, Challenge] =
      Challenge.fromBytes(bytes(path, purpose, 0).take(Sigma.ChallengeSize.toLong))
  }

  /** The prefix of the key every random value is drawn under (sigma.md section 7). */
  private val Domain = ByteVector.view("dilf4s/sigma/prover/v2".getBytes(US_ASCII))

  /** A length or count: 8 bytes, big-endian. */
  private def count(n: Long): ByteVector = ByteVector.fromLong(n)

  /**
   * The key's input: the domain, then the seed, the usable secrets (32 bytes each), the statement and the message, each
   * after its length or count, so no two calls share an input unless every part is equal.
   */
  private def keyInput(seed: ByteVector, usable: Vector[BigInt], statement: ByteVector, message: ByteVector): ByteVector =
    Domain ++ count(seed.size) ++ seed ++ count(usable.size.toLong) ++ usable.foldLeft(ByteVector.empty)(
      _ ++ Secp256k1Group.scalarBytes(_)
    ) ++
    count(statement.size) ++ statement ++ count(message.size) ++ message

  private val Nonce = 0
  private val Response = 1
  private val ChildChallenge = 2
  private val Coefficient = 3

  // ---- step 1: which nodes are real

  private enum Plan {
    case Leaf(prop: Dlog | DhTuple, path: Vector[Int], witness: Option[BigInt])
    case Node(prop: Conjecture, path: Vector[Int], satisfied: Boolean, children: Vector[Plan])

    def real: Boolean = this match {
      case Leaf(_, _, w)    => w.isDefined
      case Node(_, _, r, _) => r
    }
  }

  private def plan(prop: SigmaProp, path: Vector[Int], witness: (Dlog | DhTuple) => Option[BigInt]): Plan =
    prop match {
      case leaf: (Dlog | DhTuple) => Plan.Leaf(leaf, path, witness(leaf))
      case node: Conjecture =>
        val cs = node.children.zipWithIndex.map { case (c, i) => plan(c, path :+ i, witness) }
        val real = node match {
          case And(_)          => cs.forall(_.real)
          case Or(_)           => cs.exists(_.real)
          case Threshold(k, _) => cs.count(_.real) >= k
        }
        Plan.Node(node, path, real, cs)
    }

  /** Step 1, top-down: under a real OR keep one real child, under a real threshold `k`; everything else simulates. */
  private def prune(p: Plan): Plan =
    p match {
      case leaf: Plan.Leaf                  => leaf
      case Plan.Node(prop, path, false, cs) => Plan.Node(prop, path, false, cs.map(simulated))
      case Plan.Node(prop, path, true, cs) =>
        val keep = prop match {
          case Or(_)           => 1
          case Threshold(k, _) => k
          case And(_)          => cs.size
        }
        val kept = cs.zipWithIndex.filter(_._1.real).map(_._2).take(keep).toSet
        Plan.Node(prop, path, true, cs.zipWithIndex.map { case (c, i) => if (kept.contains(i)) prune(c) else simulated(c) })
    }

  private def simulated(p: Plan): Plan =
    p match {
      case Plan.Leaf(prop, path, _)     => Plan.Leaf(prop, path, scala.None)
      case Plan.Node(prop, path, _, cs) => Plan.Node(prop, path, false, cs.map(simulated))
    }

  // ---- step 2: simulated transcripts and real commitments

  private enum Draft {
    case RealLeaf(prop: Dlog | DhTuple, w: BigInt, r: BigInt, commitment: ByteVector)
    case SimLeaf(prop: Dlog | DhTuple, e: Challenge, z: BigInt, commitment: ByteVector)
    case RealNode(prop: Conjecture, children: Vector[Draft])
    case SimNode(prop: Conjecture, e: Challenge, poly: Option[Gf2Poly], children: Vector[Draft])

    def challenge: Option[Challenge] = this match {
      case SimLeaf(_, e, _, _)                   => Option(e)
      case SimNode(_, e, _, _)                   => Option(e)
      case RealLeaf(_, _, _, _) | RealNode(_, _) => scala.None
    }
  }

  private def real(p: Plan, coins: Coins): Either[Error, Draft] =
    p match {
      case Plan.Leaf(leaf, path, witness) =>
        Invariants.witness(path, witness).map { w =>
          val r = coins.scalar(path, Nonce)
          val a = leaf match {
            case Dlog(_)             => Secp256k1Group.base(r).bytes
            case DhTuple(g, h, _, _) => (g * r).bytes ++ (h * r).bytes
          }
          Draft.RealLeaf(leaf, w, r, a)
        }
      case Plan.Node(prop, path, satisfied, cs) =>
        Invariants.realNode(prop, path, satisfied, cs.map(_.real)) >>
        cs.traverse(c => if (c.real) real(c, coins) else coins.challenge(pathOf(c), ChildChallenge).flatMap(simulate(c, _, coins)))
          .map(Draft.RealNode(prop, _))
    }

  private def pathOf(p: Plan): Vector[Int] = p match {
    case Plan.Leaf(_, path, _)    => path
    case Plan.Node(_, path, _, _) => path
  }

  /** A simulated subtree whose challenge is `e`. */
  private def simulate(p: Plan, e: Challenge, coins: Coins): Either[Error, Draft] =
    p match {
      case Plan.Leaf(leaf, path, _) =>
        val z = coins.scalar(path, Response)
        Draft.SimLeaf(leaf, e, z, Sigma.commitment(leaf, e.bytes, z)).asRight
      case Plan.Node(prop, path, _, cs) =>
        prop match {
          case Or(_) =>
            cs.dropRight(1).traverse(c => coins.challenge(pathOf(c), ChildChallenge)).flatMap { firsts =>
              val last = firsts.foldLeft(e)(_.xor(_))
              cs.zip(firsts :+ last)
                .traverse { case (c, ce) => simulate(c, ce, coins) }
                .map(Draft.SimNode(prop, e, scala.None, _))
            }
          case Threshold(k, _) =>
            for {
              higher <- (1 to cs.size - k).toVector.traverse(d => coins.challenge(path :+ d, Coefficient).map(_.field))
              poly = Gf2Poly(e.field +: higher)
              numbered <- ChildPoint.number(cs).leftMap(Error.InvalidChildren(_))
              children <- numbered.traverse { case (c, x) => simulate(c, Challenge.of(poly(x)), coins) }
            } yield Draft.SimNode(prop, e, Option(poly), children)
          case And(_) => cs.traverse(simulate(_, e, coins)).map(Draft.SimNode(prop, e, scala.None, _))
        }
    }

  // ---- step 3 and 4: the root challenge, real challenges top-down, responses

  private enum Proved {
    case Leaf(e: Challenge, z: BigInt)
    case Node(prop: Conjecture, e: Challenge, poly: Option[Gf2Poly], children: Vector[Proved])

    def challenge: Challenge = this match {
      case Leaf(e, _)       => e
      case Node(_, e, _, _) => e
    }
  }

  private def commitments(d: Draft): Vector[ByteVector] =
    d match {
      case Draft.RealLeaf(_, _, _, a) => Vector(a)
      case Draft.SimLeaf(_, _, _, a)  => Vector(a)
      case Draft.RealNode(_, cs)      => cs.flatMap(commitments)
      case Draft.SimNode(_, _, _, cs) => cs.flatMap(commitments)
    }

  private def settle(d: Draft, e: Challenge): Either[Error, Proved] =
    d match {
      case Draft.SimLeaf(_, se, z, _) => Proved.Leaf(se, z).asRight
      case Draft.SimNode(prop, se, poly, cs) =>
        cs.zipWithIndex.traverse {
          case (c, index) =>
            Invariants.simulatedChallenge(index, c.challenge).flatMap(settle(c, _))
        }.map(Proved.Node(prop, se, poly, _))
      case Draft.RealLeaf(_, w, r, _) => Proved.Leaf(e, (r + BigInt(1, e.bytes.toArray) * w).mod(q)).asRight
      case Draft.RealNode(prop, cs) =>
        prop match {
          case Or(_) =>
            val others = cs.flatMap(_.challenge.toList).foldLeft(e)(_.xor(_))
            cs.traverse(c => settle(c, c.challenge.getOrElse(others))).map(Proved.Node(prop, e, scala.None, _))
          case Threshold(_, _) =>
            ChildPoint.number(cs).leftMap(Error.InvalidChildren(_)).flatMap { numbered =>
              val simulated = numbered.flatMap { case (c, x) => c.challenge.map(v => x -> v.field).toList }.toMap
              val poly = Gf2Poly.interpolate(e.field, simulated)
              numbered.traverse { case (c, x) => settle(c, Challenge.of(poly(x))) }.map(Proved.Node(prop, e, Option(poly), _))
            }
          case And(_) => cs.traverse(settle(_, e)).map(Proved.Node(prop, e, scala.None, _))
        }
    }

  /** Ergo's proof layout ([[Sigma]]): what the verifier cannot compute, in pre-order. */
  private def body(p: Proved, withChallenge: Boolean): ByteVector = {
    val own = if (withChallenge) p.challenge.bytes else ByteVector.empty
    p match {
      case Proved.Leaf(_, z) => own ++ Secp256k1Group.scalarBytes(z)
      case Proved.Node(Or(_), _, _, cs) =>
        own ++ cs.dropRight(1).foldLeft(ByteVector.empty)(_ ++ body(_, withChallenge = true)) ++ cs.lastOption.fold(ByteVector.empty)(
          body(_, withChallenge = false)
        )
      case Proved.Node(_, _, poly, cs) =>
        own ++ poly.fold(ByteVector.empty)(_.higherBytes) ++ cs.foldLeft(ByteVector.empty)(_ ++ body(_, withChallenge = false))
    }
  }

  /** The fixed-seed prover: for tests and vectors only; production draws the seed ([[prove]]). */
  private[crypto] def proveWith(
    prop:    SigmaProp,
    secrets: Vector[BigInt],
    message: ByteVector,
    seed:    ByteVector
  ): Either[Error, ByteVector] =
    // a proposition built around the smart constructors may be trivial: proving it would prove nothing
    SigmaProp.validate(prop).leftMap(Error.InvalidProposition(_)).flatMap(proveChecked(_, secrets, message, seed))

  private def proveChecked(
    prop:    SigmaProp,
    secrets: Vector[BigInt],
    message: ByteVector,
    seed:    ByteVector
  ): Either[Error, ByteVector] = {
    val usable = secrets.filter(w => w > 0 && w < q)
    // one base multiplication per secret, not one per secret per leaf; w -> w·G is injective below q
    val byPublicKey = usable.map(w => Secp256k1Group.base(w).bytes -> w).toMap
    def witness(leaf: Dlog | DhTuple): Option[BigInt] = leaf match {
      case Dlog(pk)            => byPublicKey.get(pk.bytes)
      case DhTuple(g, h, u, v) => usable.find(w => g * w == u && h * w == v)
    }
    val planned = prune(plan(prop, Vector.empty, witness))
    for {
      // the key only once the secrets satisfy the proposition: a refusal hashes nothing
      coins <- Either.cond(
        planned.real,
        Coins(hasher.digest(keyInput(seed, usable, Sigma.statementBytes(prop), message)).bytes),
        Error.UnsatisfiedProposition
      )
      draft  <- real(planned, coins)
      e0     <- Challenge.fromBytes(Sigma.challenge(Sigma.fiatShamir(prop, commitments(draft)), message))
      proved <- settle(draft, e0)
    } yield body(proved, withChallenge = true)
  }
}
