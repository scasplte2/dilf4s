package xyz.kd5ujc.modelsgen

import cats.syntax.all._

/**
 * Emits Scala 3 types and `xyz.kd5ujc.core.canonical.Codec`s for the **dilf4s canonical profile** of CDDL: the subset
 * that fits the canonical data model (docs/specs/canonical-encoding.md). The profile itself lives in [[Profile]], which
 * the TypeScript and Rust emitters share.
 *
 *   - a map of text-literal keys (each required or `?` optional) is a case class
 *   - a labelled integer enumeration `&(a: 1, b: 2)` is an enum carrying its wire values
 *   - a choice of map rules is a union type, decoded by key set; the choice must be unambiguous (some required key of
 *     one alternative is outside the other, for every pair), which is checked here, not at run time. A choice of texts
 *     only also lists them (`values`)
 *   - an error family is a sealed trait with a case class (or object) per kind, each giving its `kind`, and a codec of
 *     a map of its `"kind"` and that kind's fields. A family the reference implements natively
 *     ([[CanonicalEmitter.NativeErrorFamily]]) is emitted the same way, as its wire view (the profile refuses free text
 *     in a family, so every family has its view)
 *   - anything else in the profile (a primitive, a range, a sized string, a homogeneous array, a reference) is an alias
 *
 * Everything outside the profile (integer map keys, tags, floats, groups, inline choices) is a typed [[GenError]].
 * Output is deterministic: rules in name order, one file per module.
 */
final class CanonicalEmitter(schema: Schema, packagePrefix: String) {

  import CanonicalEmitter._

  private val profile = new Profile(schema)

  /** Every rule of the schema the profile accepts, with its model: what the walks of a recursive model are read from. */
  private lazy val recursion = new Recursion(
    schema.modules.toVector
      .flatMap((m, module) => module.rules.keys.map(QName(m, _)))
      .flatMap(q => profile.rule(q).toOption.map(q -> _))
      .toMap
  )

  /**
   * The pivot of the cycle `rule` lies on ([[Recursion.pivotOf]]), if it lies on one: a cycle whose records hold more
   * than one of its rules is refused for Scala, whose walks keep a stack of one rule, as for Rust.
   */
  private def pivotOf(rule: QName): Either[GenError, Option[QName]] =
    recursion
      .pivotOf(rule)
      .leftMap(r => GenError.Unsupported(rule.toString, UnsupportedFeature.OutsideProfile(ProfileRefusal.ForLanguage(Language.Scala, r))))

  def typeName(q: QName): String = pascal(q.name)
  private def qualified(from: String, q: QName): String =
    if (q.module == from) typeName(q) else s"$packagePrefix.${CanonicalEmitter.packageSegment(q.module)}.${typeName(q)}"

  /**
   * Scala type and codec expression of a type in field or element position. `full` names every rule in full, as an
   * error family's companion does: one of its kinds may be named like a rule its fields hold.
   */
  private def tc(rule: QName, t: FieldType, full: Boolean = false): (String, String) = t match {
    case FieldType.Uint                                                           => ("BigInt", "Codec.uint")
    case FieldType.Int                                                            => ("BigInt", "Codec.int")
    case FieldType.Nint                                                           => ("BigInt", "Codec.nint")
    case FieldType.Bytes                                                          => ("ByteVector", "Codec.bytes")
    case FieldType.Text                                                           => ("String", "Codec.text")
    case FieldType.Bool                                                           => ("Boolean", "Codec.bool")
    case FieldType.IntRange(lo, hi) if lo >= Int.MinValue && hi <= Int.MaxValue   => ("Int", s"Codec.intIn($lo, $hi)")
    case FieldType.IntRange(lo, hi) if lo >= Long.MinValue && hi <= Long.MaxValue => ("Long", s"Codec.longIn(${lo}L, ${hi}L)")
    case FieldType.IntRange(lo, hi)   => ("BigInt", s"""Codec.intRange(Some(BigInt("$lo")), Some(BigInt("$hi")))""")
    case FieldType.SizedBytes(lo, hi) => ("ByteVector", s"Codec.sizedBytes(${lo}L, ${bound(hi, "L")})")
    case FieldType.SizedText(lo, hi)  => ("String", s"Codec.sizedText($lo, ${bound(hi, "")})")
    case FieldType.Ref(q) =>
      val name = if (full) s"$packagePrefix.${CanonicalEmitter.packageSegment(q.module)}.${typeName(q)}" else qualified(rule.module, q)
      (name, s"Codec.defer($name.codec)")
    case FieldType.AnyValue                => ("CanonicalValue", "Codec.any")
    case FieldType.LitInt(v)               => (s"$v", s"Codec.literalInt[$v]($v)")
    case FieldType.LitText(v)              => (literal(v), s"Codec.literalText[${literal(v)}](${literal(v)})")
    case FieldType.Matching(pattern, None) => ("String", s"Codec.matching($Core.TextPattern.${RustEmitter.patternName(pattern)})")
    case FieldType.Matching(pattern, Some((lo, hi))) =>
      ("String", s"Codec.sizedMatching($Core.TextPattern.${RustEmitter.patternName(pattern)}, $lo, ${bound(hi, "")})")
    case FieldType.TextMap(value) =>
      val (t, c) = tc(rule, value, full)
      (s"CanonicalEntries[$t]", s"Codec.textMap($c)")
    case FieldType.Vec(element, min, max) =>
      val (et, ec) = tc(rule, element, full)
      (s"Vector[$et]", s"Codec.vector($ec, $min, ${max.fold("None")(m => s"Some($m)")})")
    // an error's field: the core's Preview, decoded only as `Preview.of` could have built it
    case FieldType.Preview => ("xyz.kd5ujc.core.canonical.Preview", "Codec.preview")
  }

  /** A record's documentation: its rule's, then each documented field's as a Scaladoc `@param`. */
  private def recordDoc(rule: QName, profiled: Vector[ProfileField], fs: Vector[Field]): String = {
    val params = profiled.zip(fs).collect {
      case (p, f) if p.doc.nonEmpty => s"@param ${f.name.stripPrefix("`").stripSuffix("`")} ${p.doc.mkString(" ")}"
    }
    val ruleDoc = schema.doc(rule)
    scaladoc(ruleDoc ++ (if (ruleDoc.nonEmpty && params.nonEmpty) Vector("") else Vector.empty) ++ params, "")
  }

  private def bound(hi: Int, suffix: String): String = if (hi == Int.MaxValue) "None" else s"Some($hi$suffix)"

  private final case class Field(key: String, name: String, tpe: String, codec: String, optional: Boolean)

  private def fields(rule: QName, profiled: Vector[ProfileField], full: Boolean = false): Either[GenError, Vector[Field]] = {
    val fs = profiled.map { f =>
      val (t, c) = tc(rule, f.tpe, full)
      Field(f.key, fieldName(f.key), t, c, f.optional)
    }
    fs.groupBy(_.name)
      .toVector
      .sortBy(_._1)
      .collectFirst { case (n, xs) if xs.size > 1 => GenError.NameClash(rule.toString, n, xs.map(_.key)) }
      .orElse(fs.collectFirst { case f if reservedFields(f.name) => GenError.ReservedName(rule.toString, Language.Scala, f.name) })
      .toLeft(fs)
  }

  private def record(rule: QName, profiled: Vector[ProfileField]): Either[GenError, String] =
    (fields(rule, profiled), pivotOf(rule)).tupled.map { (fs, pivot) =>
      val n = typeName(rule)
      val params = fs.map(f => s"${f.name}: ${if (f.optional) s"Option[${f.tpe}]" else f.tpe}").mkString(", ")
      val enc = fs
        .map(f => s"""        Codec.${if (f.optional) "optionalField" else "field"}("${f.key}", ${f.codec}, a.${f.name}, inner)""")
        .mkString(",\n")
      val keys = fs.map(f => s""""${f.key}"""").mkString(", ")
      val dec = fs
        .map(f => s"""        ${f.name} <- fields$$.${if (f.optional) "optional" else "required"}("${f.key}")(using ${f.codec}.decoder)""")
        .mkString("\n")
      val body =
        if (fs.isEmpty) s"CanonicalDecoder.decoded($n())"
        else s"for {\n$dec\n      } yield $n(${fs.map(_.name).mkString(", ")})"
      // a record of a recursive model's cycle compares, hashes and renders through its pivot's walks
      val walked = pivot.fold("")(p => walkedBy(n, typeName(p)))
      val walks = pivot.filter(_ == rule).fold("")(_ => walksOf(rule, Right(parts(profiled, fs, rule))))
      s"""${recordDoc(rule, profiled, fs)}final case class $n($params)$walked
         |
         |object $n {
         |  lazy val codec: Codec[$n] = Codec.leveled(
         |    (${if (fs.isEmpty) "_" else "a"}, level) =>
         |      Codec.record(level)(${if (fs.isEmpty) "_" else "inner"} => List(
         |$enc
         |      )),
         |    CanonicalDecoder.record(Set($keys)) { ${if (fs.isEmpty) "_" else "fields$"} =>
         |      $body
         |    }
         |  )
         |  given Canonical[$n] = codec.canonical
         |  given CanonicalDecoder[$n] = codec.decoder$walks
         |}
         |""".stripMargin
    }

  // ---- recursive models: walks that keep their own stacks (conformance.md section 4)

  /** A data field of a record a walk takes apart: its Scala name, its type, and where it holds the pivot, if it does. */
  private final case class Part(name: String, optional: Boolean, tpe: FieldType, holds: Option[Recursion.Holding])

  /** The parts of a record of fields `fs` (`profiled`'s), each with where it holds `pivot`. */
  private def parts(profiled: Vector[ProfileField], fs: Vector[Field], pivot: QName): Vector[Part] =
    profiled.zip(fs).map((p, f) => Part(f.name, f.optional, p.tpe, recursion.holding(p.tpe, pivot)))

  /** A record of a recursive choice's cycle: its type, named in full, its name, and its parts. */
  private final case class Node(tpe: String, name: String, parts: Vector[Part])

  /**
   * The walks of choice `rule` when it is its cycle's pivot, over the records of the cycle that are its alternatives;
   * nothing for any other choice.
   */
  private def unionWalks(
    rule:    QName,
    ks:      Vector[UnionAlternative],
    texts:   Vector[String],
    choices: Vector[TextChoice]
  ): Either[GenError, String] =
    pivotOf(rule).flatMap {
      case Some(p) if p == rule =>
        val cycle = recursion.cycleOf(rule)
        val (held, others) = ks.partition(a => cycle(a.rule))
        held.traverse { a =>
          profile
            .rule(a.rule)
            .flatMap {
              case ModelRule.Record(profiled) => fields(a.rule, profiled).map(fs => parts(profiled, fs, rule))
              case _                          => Vector.empty[Part].asRight
            }
            .map(Node(fullName(a.rule), typeName(a.rule), _))
        }
          .map(nodes => walksOf(rule, Left((nodes, others.nonEmpty || texts.nonEmpty || choices.nonEmpty))))
      case _ => "".asRight
    }

  private def fullName(q: QName): String = s"$packagePrefix.${CanonicalEmitter.packageSegment(q.module)}.${typeName(q)}"

  /** A record of a recursive model's cycle: its equality, hash and rendering, its pivot's walks (named `pivot`). */
  private def walkedBy(n: String, pivot: String): String =
    s""" {
       |
       |  /** The derived equality, compared from a worklist: a `$pivot` holds itself as deep as a caller builds it. */
       |  override def equals(that: scala.Any): Boolean =
       |    that match {
       |      case b: $n => $pivot.same(this, b)
       |      case _ => false
       |    }
       |
       |  /** The derived hash, computed on a stack of its own. */
       |  override def hashCode: Int = $pivot.hashed(this)
       |
       |  /** The derived rendering to `Walks.Depth` levels of `$pivot`, each deeper one `…`. */
       |  override def toString: String = $pivot.rendered(this)
       |}""".stripMargin

  /** What comparing two values of a field's Scala type costs, which orders a walk's checks: the cheap ones first. */
  private enum Cost {

    /** Compared in O(1): an integer, a flag, a literal, a choice of texts. */
    case Scalar

    /** A text, bytes, an array or a map: its length, compared first, then its contents. */
    case Measured

    /** Contents with no length to compare first: fixed bytes, a value, a preview, a record, a choice of records. */
    case Content
  }

  /** The [[Cost]] of comparing values of `t`. */
  private def cost(t: FieldType, seen: Set[QName] = Set.empty): Cost = t match {
    case FieldType.SizedBytes(lo, hi) if lo == hi => Cost.Content
    case FieldType.Bytes | FieldType.SizedBytes(_, _) | FieldType.Text | FieldType.SizedText(_, _) | FieldType.Matching(_, _) |
        FieldType.Vec(_, _, _) | FieldType.TextMap(_) =>
      Cost.Measured
    case FieldType.AnyValue | FieldType.Preview => Cost.Content
    case FieldType.Ref(q) if !seen(q) =>
      profile.rule(q).toOption match {
        case Some(ModelRule.Alias(target))                            => cost(target, seen + q)
        case Some(ModelRule.Enumeration(_) | ModelRule.NamedTexts(_)) => Cost.Scalar
        case Some(ModelRule.Union(as, _, _)) if as.isEmpty            => Cost.Scalar
        case _                                                        => Cost.Content
      }
    case FieldType.Ref(_) => Cost.Content
    case _                => Cost.Scalar
  }

  /** How a [[Cost.Measured]] value of `t` gives its length: a text in UTF-16 units, anything else by its size. */
  private def measure(t: FieldType, seen: Set[QName] = Set.empty): String = t match {
    case FieldType.Text | FieldType.SizedText(_, _) | FieldType.Matching(_, _) => "length"
    case FieldType.Ref(q) if !seen(q) =>
      profile.rule(q).toOption match {
        case Some(ModelRule.Alias(target)) => measure(target, seen + q)
        case _                             => "size"
      }
    case _ => "size"
  }

  /**
   * The walks of recursive model `rule` (a choice of `nodes`, with other alternatives when the flag says so, or a record
   * of parts): its equality, compared from a worklist of pairs, each node's fields and shape checked before the pairs
   * it holds are pushed, the cheap first; its hash, the derived one, on a stack of its own; and its rendering, the
   * derived one to `Walks.Depth` levels of it, recursing no deeper.
   */
  private def walksOf(rule: QName, shape: Either[(Vector[Node], Boolean), Vector[Part]]): String = {
    import Recursion.Holding
    val n = typeName(rule)
    val seg = CanonicalEmitter.packageSegment(rule.module)
    // what must agree besides the nodes held, at every level: what costs O(1) (a presence, a length, a scalar), then
    // what may cost more (contents, keys, what is nested), so a cheap difference is found first
    def shapeOf(h: Holding, x: String, y: String, i: Int): (Vector[String], Vector[String]) = {
      def all(cs: Vector[String]) = cs.mkString(" && ")
      h match {
        case Holding.Node => (Vector.empty, Vector.empty)
        case Holding.Elements(z) =>
          val (c, d) = shapeOf(z, s"v$i", s"w$i", i + 1)
          (
            Vector(s"$x.size == $y.size"),
            Option.when((c ++ d).nonEmpty)(s"$x.iterator.zip($y).forall((v$i, w$i) => ${all(c ++ d)})").toVector
          )
        case Holding.Values(z) =>
          val (c, d) = shapeOf(z, s"v$i", s"w$i", i + 1)
          val keys = s"$x.keysIterator.forall(k$i => $y.contains(k$i))"
          val nested = Option.when((c ++ d).nonEmpty)(s"$x.iterator.forall((k$i, v$i) => $y.get(k$i).forall(w$i => ${all(c ++ d)}))")
          (Vector(s"$x.size == $y.size"), keys +: nested.toVector)
      }
    }
    def checkPart(p: Part, a: String, b: String): (Vector[String], Vector[String]) = {
      val (x, y) = (s"$a.${p.name}", s"$b.${p.name}")
      val present = s"$x.isDefined == $y.isDefined"
      p.holds match {
        case None =>
          val m = measure(p.tpe)
          (cost(p.tpe), p.optional) match {
            case (Cost.Scalar, _)       => (Vector(s"$x == $y"), Vector.empty)
            case (Cost.Measured, false) => (Vector(s"$x.$m == $y.$m"), Vector(s"$x == $y"))
            case (Cost.Measured, true)  => (Vector(present, s"$x.zip($y).forall((v0, w0) => v0.$m == w0.$m)"), Vector(s"$x == $y"))
            case (Cost.Content, false)  => (Vector.empty, Vector(s"$x == $y"))
            case (Cost.Content, true)   => (Vector(present), Vector(s"$x == $y"))
          }
        case Some(h) if p.optional =>
          val (c, d) = shapeOf(h, "v0", "w0", 1)
          def within(cs: Vector[String]) = Option.when(cs.nonEmpty)(s"$x.zip($y).forall((v0, w0) => ${cs.mkString(" && ")})").toVector
          (present +: within(c), within(d))
        case Some(h) => shapeOf(h, x, y, 0)
      }
    }
    def pairsOf(h: Holding, x: String, y: String, i: Int): String = h match {
      case Holding.Node                   => s"Some($x -> $y).iterator"
      case Holding.Elements(Holding.Node) => s"$x.iterator.zip($y)"
      case Holding.Elements(z)            => s"$x.iterator.zip($y).flatMap((v$i, w$i) => ${pairsOf(z, s"v$i", s"w$i", i + 1)})"
      case Holding.Values(Holding.Node)   => s"$x.iterator.flatMap((k$i, v$i) => $y.get(k$i).map(v$i -> _))"
      case Holding.Values(z) =>
        s"$x.iterator.flatMap((k$i, v$i) => $y.get(k$i).iterator.flatMap(w$i => ${pairsOf(z, s"v$i", s"w$i", i + 1)}))"
    }
    def pairPart(p: Part, a: String, b: String): Option[String] = p.holds.map { h =>
      val (x, y) = (s"$a.${p.name}", s"$b.${p.name}")
      (h, p.optional) match {
        case (Holding.Node, true) => s"$x.iterator.zip($y)"
        case (_, true)            => s"$x.iterator.zip($y).flatMap((v0, w0) => ${pairsOf(h, "v0", "w0", 1)})"
        case (_, false)           => pairsOf(h, x, y, 0)
      }
    }
    // the fields' and shapes' checks first, the cheap before the costly, so no pair is pushed for nodes that differ
    def matchedOf(ps: Vector[Part], a: String, b: String, indent: String): String = {
      val (cheap, costly) = ps.map(checkPart(_, a, b)).unzip
      val checks = cheap.flatten ++ costly.flatten
      val pairs = ps.flatMap(pairPart(_, a, b)).mkString(s" ++\n$indent  ")
      val held = if (pairs.isEmpty) "None.iterator" else pairs
      if (checks.isEmpty) s"Some($held)"
      else s"Option.when(\n$indent  ${checks.mkString(s" &&\n$indent    ")}\n$indent)(\n$indent  $held\n$indent)"
    }
    def stepOf(h: Holding, x: String, i: Int): String = h match {
      case Holding.Node                   => s"Walks.defer(hashing($x))"
      case Holding.Elements(Holding.Node) => s"Walks.each($x)(hashing)"
      case Holding.Elements(z)            => s"Walks.each($x)(v$i => ${stepOf(z, s"v$i", i + 1)})"
      case Holding.Values(Holding.Node)   => s"Walks.entries($x)(hashing)"
      case Holding.Values(z)              => s"Walks.entries($x)(v$i => ${stepOf(z, s"v$i", i + 1)})"
    }
    def stepPart(h: Holding, p: Part, a: String): String = (h, p.optional) match {
      case (Holding.Node, true) => s"Walks.option($a.${p.name})(hashing)"
      case (_, true)            => s"Walks.option($a.${p.name})(v0 => ${stepOf(h, "v0", 1)})"
      case (_, false)           => stepOf(h, s"$a.${p.name}", 0)
    }
    def hashOf(name: String, ps: Vector[Part], a: String, indent: String): String = {
      val named = ps.zipWithIndex.map((p, i) => (p, s"h$i"))
      val steps = named.collect { case (p @ Part(_, _, _, Some(h)), v) => s"$indent  $v <- ${stepPart(h, p, a)}" }
      val fields = named.map((p, v) => if (p.holds.nonEmpty) v else s"$a.${p.name}")
      val hash = s"""Walks.productHash("$name"${fields.map(", " + _).mkString})"""
      if (steps.isEmpty) s"Walks.now($hash)" else s"for {\n${steps.mkString("\n")}\n$indent} yield $hash"
    }
    def shownOf(h: Holding, x: String, i: Int): String = h match {
      case Holding.Node                   => s"shown($x, depth + 1)"
      case Holding.Elements(Holding.Node) => s"$x.map(shown(_, depth + 1))"
      case Holding.Elements(z)            => s"$x.map(v$i => ${shownOf(z, s"v$i", i + 1)})"
      case Holding.Values(Holding.Node)   => s"Walks.mapped($x)(shown(_, depth + 1))"
      case Holding.Values(z)              => s"Walks.mapped($x)(v$i => ${shownOf(z, s"v$i", i + 1)})"
    }
    def shownPart(p: Part, a: String): String = (p.holds, p.optional) match {
      case (None, _)                  => s"$a.${p.name}"
      case (Some(Holding.Node), true) => s"$a.${p.name}.map(shown(_, depth + 1))"
      case (Some(h), true)            => s"$a.${p.name}.map(v0 => ${shownOf(h, "v0", 1)})"
      case (Some(h), false)           => shownOf(h, s"$a.${p.name}", 0)
    }
    def renderOf(name: String, ps: Vector[Part], a: String): String =
      s"""Walks.rendered("$name"${ps.map(", " + shownPart(_, a)).mkString})"""
    val (matched, hashing, shown) = shape match {
      case Left((nodes, others)) =>
        val i3 = "      "
        val mismatched = Option.when(others)(s"${i3}case (_: (${nodes.map(_.tpe).mkString(" | ")}), _) => None")
        val rest = if (others) s"${i3}case _ => Option.when(a == b)(None.iterator)" else s"${i3}case _ => None"
        val matchedArms = nodes.map(x => s"${i3}case (a: ${x.tpe}, b: ${x.tpe}) =>\n$i3  ${matchedOf(x.parts, "a", "b", s"$i3  ")}") ++
          mismatched.toVector ++ Option.when(others || nodes.size > 1)(rest).toVector
        val hashArms = nodes.map(x => s"${i3}case a: ${x.tpe} =>\n$i3  ${hashOf(x.name, x.parts, "a", s"$i3  ")}") ++
          Option.when(others)(s"${i3}case other => Walks.now(other.##)").toVector
        val shownArms = nodes.map(x => s"${i3}case a: ${x.tpe} => ${renderOf(x.name, x.parts, "a")}") ++
          Option.when(others)(s"${i3}case other => other.toString").toVector
        (
          s"    (a, b) match {\n${matchedArms.mkString("\n")}\n    }",
          s"    e match {\n${hashArms.mkString("\n")}\n    }",
          s"      e match {\n${shownArms.map("  " + _).mkString("\n")}\n      }"
        )
      case Right(ps) =>
        (s"    ${matchedOf(ps, "a", "b", "    ")}", s"    ${hashOf(n, ps, "e", "    ")}", s"      ${renderOf(n, ps, "e")}")
    }
    s"""
       |
       |  /** Whether `a` and `b` are the same `$n`, compared from a worklist: the derived equality, on a stack of its own. */
       |  private[$seg] def same(a: $n, b: $n): Boolean = Walks.same[$n](a, b)(matched)
       |
       |  /** `a`'s hash, the derived one, computed on a stack of its own. */
       |  private[$seg] def hashed(a: $n): Int = hashing(a).value
       |
       |  /** `a`'s rendering, the derived one to `Walks.Depth` levels of `$n`, each deeper one `…`. */
       |  private[$seg] def rendered(a: $n): String = shown(a, 0)
       |
       |  /** The pairs of `$n`s that `a` and `b` hold, if they agree but for those: cheap checks first. */
       |  private def matched(a: $n, b: $n): Option[scala.collection.Iterator[($n, $n)]] =
       |$matched
       |
       |  /** `e`'s derived hash, from those of the `$n`s it holds, each a step of the walk's own stack. */
       |  private def hashing(e: $n): Walks.Step[Int] =
       |$hashing
       |
       |  /** `e` as the derived rendering shows it, `depth` levels of `$n` into the rendering: `…` past `Walks.Depth`. */
       |  private def shown(e: $n, depth: Int): String =
       |    if (depth >= Walks.Depth) Walks.Elided
       |    else
       |$shown""".stripMargin
  }

  private def enumeration(rule: QName, cases: Vector[(String, BigInt)]): Either[GenError, String] = {
    val n = typeName(rule)
    cases.collectFirst {
      case (l, _) if reservedCases(pascal(l)) => GenError.ReservedName(rule.toString, Language.Scala, pascal(l))
    }.toLeft {
      s"""${doc(rule)}enum $n(val wire: BigInt) {
       |${cases.map { case (l, v) => s"""  case ${pascal(l)} extends $n(BigInt("$v"))""" }.mkString("\n")}
       |}
       |
       |object $n {
       |  lazy val codec: Codec[$n] = Codec(
       |    e => Codec.int.encode(e.wire),
       |    CanonicalDecoder.int.emap(i => $n.values.find(_.wire == i).toRight(xyz.kd5ujc.core.canonical.DecodeReason.UnknownEnumInteger(xyz.kd5ujc.core.canonical.Preview.of("$n"), i.signum < 0, xyz.kd5ujc.core.canonical.MagnitudeBits.of(i))))
       |  )
       |  given Canonical[$n] = codec.canonical
       |  given CanonicalDecoder[$n] = codec.decoder
       |}
       |""".stripMargin
    }
  }

  private def union(
    rule:    QName,
    ks:      Vector[UnionAlternative],
    texts:   Vector[String],
    choices: Vector[TextChoice]
  ): Either[GenError, String] = {
    val n = typeName(rule)
    val literalMembers = texts.map(t => NamedText(pascal(t), t, Vector.empty))
    if (ks.isEmpty && choices.isEmpty) namedTexts(rule, literalMembers)
    else
      (validateTextMembers(rule, literalMembers, Set("Literal", "Set", "Vector")), unionWalks(rule, ks, texts, choices)).tupled.map {
        (_, walks) =>
          def full(q: QName): String = s"$packagePrefix.${CanonicalEmitter.packageSegment(q.module)}.${typeName(q)}"
          val names = ks.map(a => full(a.rule)) ++ choices.map(c => full(c.rule))
          val literalType = Option.when(texts.nonEmpty)(s"$n.Literal")
          val enc = (names.map(t => s"        case a: $t => $t.codec.encodeAt(a, level)") ++
            literalType.map(_ => "        case a: Literal => Codec.text.encodeAt(a.wire, level)"))
            .mkString("\n")
          val members = literalMembers.map(m => m.text -> s"$n.${m.name}") ++ choices.flatMap { c =>
            c.texts.zip(c.names).map((t, m) => t -> s"${full(c.rule)}.$m")
          }
          val textAlts = members.map((t, v) => s"(${literal(t)}, $v: $n)").mkString(", ")
          val values =
            if (ks.nonEmpty) ""
            else s"\n  /** Every alternative, in schema order. */\n  val values: Vector[$n] = Vector(${members.map(_._2).mkString(", ")})\n"
          val literalCases =
            if (literalMembers.isEmpty) ""
            else {
              val cases = literalMembers.map(m => s"    case ${m.name} extends Literal(${literal(m.text)})").mkString("\n")
              s"\n  enum Literal(val wire: String) {\n$cases\n  }\n  export Literal.{${literalMembers.map(_.name).mkString(", ")}}\n"
            }
          def set(s: Set[String]) = s"Set(${s.toList.sorted.map(literal).mkString(", ")})"
          val sel = ks.map { a =>
            s"        (${set(a.required)}, ${set(a.allowed)}, ${full(a.rule)}.codec.decoder.map(x => x: $n))"
          }.mkString(",\n")
          s"""${doc(rule)}type $n = ${(names ++ literalType).mkString(" | ")}
         |
         |object $n {$literalCases$values
         |  lazy val codec: Codec[$n] = Codec.leveled(
         |    (value, level) =>
         |      value match {
         |$enc
         |      },
         |    Codec.choice[$n](List(
         |$sel
         |      ), List($textAlts))
         |  )$walks
         |}
         |""".stripMargin
      }
  }

  /**
   * A sealed trait with one case per kind (a kind without fields is a case object), and its codec: a map of the kind's
   * `"kind"` and fields, decoded by its kind first ([[xyz.kd5ujc.core.canonical.CanonicalDecoder.family]]). The
   * companion names the core's `Canonical` and `CanonicalDecoder` in full, so a kind may be named like them
   * (`decode-reason`'s `Canonical`). A native family's view says which native type projects onto it.
   */
  private def errorFamily(rule: QName, kinds: QName, cases: Vector[ErrorCase]): Either[GenError, String] = {
    val n = typeName(rule)
    val k = qualified(rule.module, kinds)
    val clash = cases.collectFirst {
      case c if (reservedTypes(c.kind) && !familyQualified(c.kind)) || c.kind == n || c.kind == typeName(kinds) =>
        GenError.ReservedName(rule.toString, Language.Scala, c.kind)
    }
    clash.toLeft(()).flatMap(_ => cases.traverse(c => fields(rule, c.fields, full = true).map(c -> _))).map { withFields =>
      val members = withFields.map {
        case (c, fs) =>
          val body = s" extends $n {\n    def kind: $k = $k.${c.member}\n  }"
          // the kind's documentation, then each documented field's
          val params = c.fields.zip(fs).collect {
            case (p, f) if p.doc.nonEmpty => s"@param ${f.name.stripPrefix("`").stripSuffix("`")} ${p.doc.mkString(" ")}"
          }
          val kindDoc = scaladoc(c.doc ++ (if (c.doc.nonEmpty && params.nonEmpty) Vector("") else Vector.empty) ++ params, "  ")
          if (fs.isEmpty) s"$kindDoc  case object ${c.kind}$body"
          else
            s"$kindDoc  final case class ${c.kind}(${fs.map(f => s"${f.name}: ${if (f.optional) s"Option[${f.tpe}]" else f.tpe}").mkString(", ")})$body"
      }
      val encodes = withFields.map {
        case (c, fs) =>
          val kind = s"""            Codec.field("kind", Codec.text, ${literal(c.kind)}, inner)"""
          val entries =
            kind +: fs.map(f =>
              s"""            Codec.${if (f.optional) "optionalField" else "field"}("${f.key}", ${f.codec}, a.${f.name}, inner)"""
            )
          // kinds named through the family, so a kind named like a core type is never taken for an import of it
          val pattern = if (fs.isEmpty) s"$n.${c.kind}" else s"a: $n.${c.kind}"
          s"        case $pattern =>\n          Codec.record(level)(inner => List(\n${entries.mkString(",\n")}\n          ))"
      }
      val decodes = withFields.map {
        case (c, fs) =>
          val keys = ("kind" +: fs.map(_.key)).map(literal).mkString(", ")
          val build =
            if (fs.isEmpty) s"{ _ => $Core.CanonicalDecoder.decoded($n.${c.kind}) }"
            else {
              val dec = fs
                .map(f =>
                  s"""            ${f.name} <- fields$$.${
                      if (f.optional) "optional" else "required"
                    }("${f.key}")(using ${f.codec}.decoder)"""
                )
                .mkString("\n")
              s"{ fields$$ =>\n          for {\n$dec\n          } yield $n.${c.kind}(${fs.map(_.name).mkString(", ")})\n        }"
            }
          s"      ${literal(c.kind)} -> $Core.CanonicalDecoder.record[$n](Set($keys)) $build"
      }
      val view = NativeErrorFamily
        .fromRule(rule)
        .fold(Vector.empty[String])(f =>
          Vector(
            "",
            s"The wire view of the reference's native `${f.native}`, which projects onto it through a",
            s"`xyz.kd5ujc.core.canonical.WireProjection[${f.native}, $n]` (conformance.md section 6)."
          )
        )
      s"""${scaladoc(
          Vector(s"`${rule.name}` (`shared/schemas/${rule.module}.cddl`): an error family, by kind ([[$k]]).") ++ paragraph(
            schema.doc(rule)
          ) ++ view,
          ""
        )}sealed trait $n extends Product with Serializable {
         |
         |  /** This error's kind. */
         |  def kind: $k
         |}
         |
         |object $n {
         |${members.mkString("\n\n")}
         |
         |  lazy val codec: Codec[$n] = Codec.leveled(
         |    (value, level) =>
         |      value match {
         |${encodes.mkString("\n")}
         |      },
         |    $Core.CanonicalDecoder.family[$n](
         |${decodes.mkString(",\n")}
         |    )
         |  )
         |  given $Core.Canonical[$n] = codec.canonical
         |  given $Core.CanonicalDecoder[$n] = codec.decoder
         |}
         |""".stripMargin
    }
  }

  private def validateTextMembers(
    rule:          QName,
    members:       Vector[NamedText],
    extraReserved: Set[String] = Set.empty
  ): Either[GenError, Unit] = {
    val invalid = members.collectFirst {
      case m if !Profile.isIdentifier(m.name) =>
        GenError.Unsupported(rule.toString, UnsupportedFeature.OutsideProfile(ProfileRefusal.InvalidAlternativeName(m.text)))
      case m if reservedCases(m.name) || reservedNamed(m.name) || extraReserved(m.name) || m.name == typeName(rule) =>
        GenError.ReservedName(rule.toString, Language.Scala, m.name)
    }
    val clash = members.groupBy(_.name).toVector.sortBy(_._1).collectFirst {
      case (name, ms) if ms.size > 1 => GenError.NameClash(rule.toString, name, ms.map(_.text))
    }
    invalid.orElse(clash).toLeft(())
  }

  /** An enum carrying each member's text, encoded as that text; its members are named by their rules. */
  private def namedTexts(rule: QName, members: Vector[NamedText]): Either[GenError, String] = {
    val n = typeName(rule)
    validateTextMembers(rule, members).map { _ =>
      val cases = members.map(m => s"${scaladoc(m.doc, "  ")}  case ${m.name} extends $n(${literal(m.text)})").mkString("\n")
      val alts = members.map(m => s"(${literal(m.text)}, $n.${m.name})").mkString(", ")
      s"""${doc(rule)}enum $n(val wire: String) {
         |$cases
         |
         |  /** The member as the schema writes it: a rendering shows the wire text, never the case's name. */
         |  override def toString: String = wire
         |}
         |
         |object $n {
         |
         |  private lazy val byWire = $n.values.iterator.map(m => m.wire -> m).toMap
         |
         |  /** The member written as `wire`, if any. */
         |  def fromWire(wire: String): Option[$n] = byWire.get(wire)
         |
         |  lazy val codec: Codec[$n] = Codec(
         |    m => Codec.text.encode(m.wire),
         |    Codec.choice[$n](List(), List($alts))
         |  )
         |}
         |""".stripMargin
    }
  }

  private def alias(rule: QName, t: FieldType): String = {
    val (tpe, codec) = tc(rule, t)
    val n = typeName(rule)
    s"""${doc(rule)}type $n = $tpe
       |
       |object $n {
       |  lazy val codec: Codec[$n] = $codec
       |}
       |""".stripMargin
  }

  /** A constant: an `Int` literal when it fits, then a `Long` one, else a `BigInt`. */
  private def constant(rule: QName, v: BigInt): String = {
    val n = typeName(rule)
    val value =
      if (v <= Int.MaxValue) s"final val $n = $v"
      else if (v <= Long.MaxValue) s"final val $n = ${v}L"
      else s"""val $n: BigInt = BigInt("$v")"""
    s"""${scaladoc(Vector(s"`${rule.name}` (`shared/schemas/${rule.module}.cddl`).") ++ paragraph(schema.doc(rule)), "")}$value
       |""".stripMargin
  }

  /** A rule's source, or none: the rule `preview` is `xyz.kd5ujc.core.canonical.Preview`, not a generated type. */
  private def emitRule(q: QName, model: ModelRule): Either[GenError, Option[String]] = model match {
    case ModelRule.Record(fs)                  => record(q, fs).map(Some(_))
    case ModelRule.Enumeration(cs)             => enumeration(q, cs).map(Some(_))
    case ModelRule.Union(alts, texts, choices) => union(q, alts, texts, choices).map(Some(_))
    // a family, or a native family's wire view
    case ModelRule.ErrorFamily(kinds, cases) => errorFamily(q, kinds, cases).map(Some(_))
    case ModelRule.Alias(t)                  => Some(alias(q, t)).asRight
    case ModelRule.Constant(v)               => Some(constant(q, v)).asRight
    case ModelRule.PreviewType               => None.asRight
    case ModelRule.NamedTexts(members)       => namedTexts(q, members).map(Some(_))
    case ModelRule.TextMember(_)             => None.asRight
  }

  /** A rule's documentation (its CDDL comment) as a Scaladoc comment, or nothing. */
  private def doc(rule: QName): String = scaladoc(schema.doc(rule), "")

  /** The source of one module, or the first profile violation. */
  def module(name: String): Either[GenError, String] =
    schema.modules.get(name).toRight(GenError.UnknownModule(name, "configuration")).flatMap { m =>
      val rules = m.rules.keys.toVector.sorted.map(QName(name, _))
      val problem = rules
        .groupBy(typeName)
        .toVector
        .sortBy(_._1)
        .collectFirst { case (t, qs) if qs.size > 1 => GenError.NameClash(name, t, qs.map(_.name)) }
        .orElse(rules.collectFirst { case q if reservedTypes(typeName(q)) => GenError.ReservedName(name, Language.Scala, typeName(q)) })
      problem match {
        case Some(e) => e.asLeft
        case None =>
          rules.traverse(q => profile.rule(q).flatMap(emitRule(q, _))).map { bodies =>
            val code = bodies.flatten.mkString("\n")
            // what the code refers to unqualified: comments, string literals, declarations and qualified names are not
            // references to an import
            val references = code.linesIterator
              .filterNot(l => l.trim.startsWith("/**") || l.trim.startsWith("*"))
              .mkString("\n")
              .replaceAll("\"(\\\\.|[^\"\\\\])*\"", "\"\"")
              .replaceAll("(case class|case object|case|trait|object|enum|type) \\w+", "")
            val canonical =
              List("Canonical", "CanonicalDecoder", "CanonicalEntries", "CanonicalValue", "Codec", "Walks")
                .filter(i => s"(?<![.\\w])$i\\b".r.findFirstIn(references).isDefined)
            val imports = List(
              Option.when(code.contains("ByteVector"))("import scodec.bits.ByteVector"),
              Option.when(canonical.nonEmpty)(s"import xyz.kd5ujc.core.canonical.{${canonical.mkString(", ")}}")
            ).flatten
            s"""// GENERATED by models-gen from shared/schemas/$name.cddl. Do not edit.
               |package $packagePrefix.${CanonicalEmitter.packageSegment(name)}
               |
               |${imports.map(_ + "\n").mkString}${if (imports.isEmpty) "" else "\n"}$code""".stripMargin
          }
      }
    }
}

object CanonicalEmitter {

  /** The core package, named in full where a generated name could shadow one of its types. */
  private val Core = "xyz.kd5ujc.core.canonical"

  /** Core types an error family's companion names in full, so a kind may be named like them. */
  private val familyQualified = Set("Canonical", "CanonicalDecoder")

  /**
   * The families the reference implements as native ADTs, each with its native type: their generated bodies are wire
   * views, onto which the native type projects (`xyz.kd5ujc.core.canonical.WireProjection`, given in its companion).
   */
  enum NativeErrorFamily(val rule: QName, val native: String) {
    case Canonical extends NativeErrorFamily(QName("codec-errors", "canonical-error"), "xyz.kd5ujc.core.canonical.CanonicalError")
    case Jlvm extends NativeErrorFamily(QName("jlvm-errors", "jlvm-error"), "xyz.kd5ujc.jlvm.JlvmError")
    case JlvmCause extends NativeErrorFamily(QName("jlvm-errors", "jlvm-crypto-cause"), "xyz.kd5ujc.jlvm.CryptoCause")
    case JlvmWarning extends NativeErrorFamily(QName("jlvm-errors", "jlvm-warning"), "xyz.kd5ujc.jlvm.Warning")
    case Sigma extends NativeErrorFamily(QName("crypto-errors", "sigma-error"), "xyz.kd5ujc.crypto.sigma.SigmaError")
    case SigmaProver extends NativeErrorFamily(QName("crypto-errors", "sigma-prover-error"), "xyz.kd5ujc.crypto.sigma.SigmaProver.Error")
    case Signing extends NativeErrorFamily(QName("crypto-errors", "crypto-error"), "xyz.kd5ujc.crypto.signing.CryptoError")
    case Key extends NativeErrorFamily(QName("crypto-errors", "key-error"), "xyz.kd5ujc.crypto.keys.KeyError")
    case Ecrecover extends NativeErrorFamily(QName("crypto-errors", "ecrecover-error"), "xyz.kd5ujc.crypto.signing.Ecrecover.Error")
    case EcrecoverKeyFault
        extends NativeErrorFamily(QName("crypto-errors", "ecrecover-key-fault"), "xyz.kd5ujc.crypto.signing.Ecrecover.KeyFault")
    case Vrf extends NativeErrorFamily(QName("crypto-errors", "vrf-error"), "xyz.kd5ujc.crypto.vrf.VrfError")
    case Kes extends NativeErrorFamily(QName("crypto-errors", "kes-error"), "xyz.kd5ujc.crypto.kes.KesError")
    case Zk extends NativeErrorFamily(QName("crypto-errors", "zk-error"), "xyz.kd5ujc.crypto.zk.ZkError")
    case Groth16 extends NativeErrorFamily(QName("crypto-errors", "groth16-error"), "xyz.kd5ujc.crypto.zk.Groth16Error")
    case Merkle extends NativeErrorFamily(QName("proofs-errors", "merkle-error"), "xyz.kd5ujc.accumulators.merkle.MerkleError")
    case Trie extends NativeErrorFamily(QName("proofs-errors", "trie-error"), "xyz.kd5ujc.accumulators.trie.TrieError")
    case PoseidonMerkle
        extends NativeErrorFamily(QName("proofs-errors", "poseidon-merkle-error"), "xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError")
    case VersionedTrie
        extends NativeErrorFamily(QName("proofs-errors", "versioned-trie-error"), "xyz.kd5ujc.accumulators.versioned.VersionedTrieError")
    case Store extends NativeErrorFamily(QName("store-errors", "store-error"), "xyz.kd5ujc.storage.StoreError")
    case Bloom extends NativeErrorFamily(QName("bloom-errors", "bloom-error"), "xyz.kd5ujc.core.bloom.BloomError")
  }

  object NativeErrorFamily {
    private val byRule = NativeErrorFamily.values.map(f => f.rule -> f).toMap
    def fromRule(rule: QName): Option[NativeErrorFamily] = byRule.get(rule)
  }

  /** Scala 3 reserved words, escaped with backticks when a key maps to one (the syntax lint reads them as code). */
  // scalafix:off DisableSyntax.noTry, DisableSyntax.noCatch, DisableSyntax.noFinally
  private val keywords = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "do",
    "else",
    "enum",
    "export",
    "extends",
    "false",
    "final",
    "finally",
    "for",
    "given",
    "if",
    "implicit",
    "import",
    "lazy",
    "match",
    "new",
    "null",
    "object",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "then",
    "throw",
    "trait",
    "true",
    "try",
    "type",
    "val",
    "var",
    "while",
    "with",
    "yield"
  )
  // scalafix:on DisableSyntax.noTry, DisableSyntax.noCatch, DisableSyntax.noFinally

  /**
   * Type names the generated code refers to unqualified: a rule with one of these names would shadow it in its file.
   * Each was confirmed by compiling generated output (the rest of Predef's and scala's types do not break it).
   */
  private val reservedTypes = Set(
    "BigInt",
    "Boolean",
    "ByteVector",
    "Canonical",
    "CanonicalDecoder",
    "CanonicalEntries",
    "CanonicalValue",
    "Codec",
    "Int",
    "List",
    "Long",
    "Map",
    "None",
    "Option",
    "Set",
    "Some",
    "String",
    "Vector",
    "Walks"
  )

  /** Terms an enumeration's own body refers to, which one of its cases would shadow. */
  private val reservedCases = Set("BigInt", "CanonicalDecoder", "Codec")

  /** Members of every case class that a field cannot override (Scala requires `override`, or they are final). */
  private val reservedFields = Set(
    "clone",
    "finalize",
    "hashCode",
    "notify",
    "notifyAll",
    "productArity",
    "productElementNames",
    "productIterator",
    "productPrefix",
    "wait"
  )

  /** Case names the generated named-texts enum body would shadow (`Option` in `fromWire`, its own `values`). */
  private val reservedNamed = Set("Option", "String", "List", "values", "wire")

  /** Blank-line-led documentation lines, or nothing: a paragraph after a comment's first line. */
  def paragraph(lines: Vector[String]): Vector[String] = if (lines.isEmpty) lines else "" +: lines

  /** `lines` as a Scaladoc or TSDoc comment at `indent`, ending in a newline; nothing for no lines. */
  /**
   * [[comment]] for Scala, whose comments nest: a slash and a star in the prose (a glob path) would open a comment the
   * generated source never closes, so the star is written as an entity Scaladoc renders as a star.
   */
  def scaladoc(lines: Vector[String], indent: String): String = comment(lines.map(_.replace("/*", "/&#42;")), indent)

  def comment(lines: Vector[String], indent: String): String =
    lines match {
      case Vector()     => ""
      case Vector(line) => s"$indent/** ${line.replace("*/", "*\\/")} */\n"
      case _            => block(lines, indent)
    }

  private def block(lines: Vector[String], indent: String): String =
    (s"$indent/**" +: lines.map(l => if (l.isEmpty) s"$indent *" else s"$indent * ${l.replace("*/", "*\\/")}") :+ s"$indent */")
      .mkString("", "\n", "\n")

  private def words(s: String): List[String] = s.split("[-_ .]+").toList.filter(_.nonEmpty)

  /** A module name as a package segment: `merkle-vectors` is `merkle_vectors`. */
  def packageSegment(module: String): String = module.map(c => if (c.isLetterOrDigit) c.toLower else '_')

  /** A Scala string literal (also usable as a singleton type) for `s`. */
  def literal(s: String): String =
    "\"" + s.flatMap {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case '\n' => "\\n"
      case c    => c.toString
    } + "\""

  def pascal(s: String): String = words(s).map(w => w.take(1).toUpperCase + w.drop(1)).mkString

  def fieldName(key: String): String = {
    val camel = words(key) match {
      case first :: rest => first + rest.map(w => w.take(1).toUpperCase + w.drop(1)).mkString
      case Nil           => "_"
    }
    if (keywords(camel)) s"`$camel`" else camel
  }
}
