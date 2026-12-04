package xyz.kd5ujc.modelsgen

import cats.syntax.all._

/**
 * Emits Rust for the dilf4s canonical profile ([[Profile]]): one module per schema file, against the runtime in
 * `lang/rust/core/src/codec.rs`. The output mirrors [[CanonicalEmitter]]: the same rules, the same shape checks, the
 * same field order. Rust-specific choices:
 *
 *   - a record is a struct; a field holding a literal (`"version": 1`) carries no data, so it is left out of the struct
 *     and written and checked by the codec
 *   - an enumeration is a fieldless enum; a union is an enum with one variant per alternative (a choice of texts it
 *     names is one variant holding that choice's enum)
 *   - an error family is an enum with a variant per kind, `kind()`, `Display`, `core::error::Error` and a codec: a map
 *     of its `"kind"` and that kind's fields, decoded by its kind first (`c::kind_of`)
 *   - an alias is a type alias plus a codec constant (`TREE_INDEX`)
 *   - integer ranges use the smallest of `u32`, `u64`, `i32`, `i64` that holds them, otherwise `BigInt`; a byte
 *     string of one fixed size is an array `[u8; N]`
 *   - a field whose type contains its own record by value is boxed
 *
 * Output is deterministic and clippy-clean; it is not rustfmt-formatted (the parent module is `#[rustfmt::skip]`).
 */
final class RustEmitter(models: Map[QName, ModelRule], docs: QName => Vector[String] = _ => Vector.empty) {

  import RustEmitter._

  private def outside(rule: QName, what: ProfileRefusal): GenError =
    GenError.Unsupported(rule.toString, UnsupportedFeature.OutsideProfile(ProfileRefusal.ForLanguage(Language.Rust, what)))

  private def typeName(q: QName): String = CanonicalEmitter.pascal(q.name)

  private def path(from: String, q: QName, name: String): String =
    if (q.module == from) name else s"super::${CanonicalEmitter.packageSegment(q.module)}::$name"

  /** Rules reachable from each rule through fields held by value (not through `Vec` or maps). */
  private val byValue: Map[QName, Set[QName]] = {
    def refs(t: FieldType): Set[QName] = t match {
      case FieldType.Ref(q) => Set(q)
      case _                => Set.empty
    }
    models.map {
      case (q, ModelRule.Record(fs))            => q -> fs.flatMap(f => refs(f.tpe)).toSet
      case (q, ModelRule.Union(as, _, cs))      => q -> (as.map(_.rule) ++ cs.map(_.rule)).toSet
      case (q, ModelRule.ErrorFamily(_, cases)) => q -> cases.flatMap(_.fields.flatMap(f => refs(f.tpe))).toSet
      case (q, ModelRule.Alias(t))              => q -> refs(t)
      case (q, _)                               => q -> Set.empty[QName]
    }
  }

  private def reaches(from: QName, to: QName): Boolean = {
    @scala.annotation.tailrec
    def go(frontier: List[QName], seen: Set[QName]): Boolean = frontier match {
      case Nil                  => false
      case q :: _ if q == to    => true
      case q :: rest if seen(q) => go(rest, seen)
      case q :: rest            => go(byValue.getOrElse(q, Set.empty).toList ++ rest, seen + q)
    }
    go(List(from), Set.empty)
  }

  /** Whether a field holds an error family directly (not through an alias). */
  private def family(t: FieldType): Boolean = t match {
    case FieldType.Ref(q) =>
      models.get(q) match {
        case Some(ModelRule.ErrorFamily(_, _)) => true
        case _                                 => false
      }
    case _ => false
  }

  /** Rust type, codec type and codec expression of a field or element type. */
  private enum Storage { case Data, Literal }
  private final case class Rs(tpe: String, codecType: String, codec: String, storage: Storage = Storage.Data)

  /**
   * `from` is the module the code is emitted into: an alias's target is expanded in the alias's own context (`rule`),
   * but every path in the result is written relative to `from`.
   */
  private def rs(rule: QName, t: FieldType, resolving: Set[QName], from: String): Either[GenError, Rs] = t match {
    case FieldType.Uint     => Rs("u64", "c::U64In", "c::UINT").asRight
    case FieldType.Int      => Rs("i128", "c::I128In", "c::INT").asRight
    case FieldType.Nint     => Rs("i128", "c::I128In", "c::NINT").asRight
    case FieldType.Bytes    => Rs("Vec<u8>", "c::Bytes", "c::Bytes").asRight
    case FieldType.Text     => Rs("String", "c::Text", "c::Text").asRight
    case FieldType.Bool     => Rs("bool", "c::Bool", "c::Bool").asRight
    case FieldType.AnyValue => Rs("c::Value", "c::Any", "c::Any").asRight
    case FieldType.IntRange(lo, hi) =>
      NativeInteger
        .forRange(lo, hi)
        .fold(Rs("c::BigInt", "c::BigIntIn", s"c::BigIntIn { lo: Some(${bigBound(lo)}), hi: Some(${bigBound(hi)}) }")) { n =>
          Rs(n.rustType, s"c::${n.rustCodec}", s"c::${n.rustCodec} { lo: ${number(lo)}, hi: ${number(hi)} }")
        }
        .asRight
    case FieldType.SizedBytes(lo, hi) if lo == hi => Rs(s"[u8; $lo]", s"c::FixedBytes<$lo>", s"c::FixedBytes::<$lo>").asRight
    case FieldType.SizedBytes(lo, hi)             => Rs("Vec<u8>", "c::SizedBytes", s"c::SizedBytes { lo: $lo, hi: ${bound(hi)} }").asRight
    case FieldType.SizedText(lo, hi)              => Rs("String", "c::SizedText", s"c::SizedText { lo: $lo, hi: ${bound(hi)} }").asRight
    case FieldType.Matching(p, None)              => Rs("String", "c::Matching", s"c::Matching(c::TextPattern::${patternName(p)})").asRight
    case FieldType.Matching(p, Some((lo, hi))) =>
      Rs(
        "String",
        "c::SizedMatching",
        s"c::SizedMatching { pattern: c::TextPattern::${patternName(p)}, lo: $lo, hi: ${bound(hi)} }"
      ).asRight
    case FieldType.LitInt(v)  => Rs("()", "c::LiteralInt", s"c::LiteralInt($v)", Storage.Literal).asRight
    case FieldType.LitText(v) => Rs("()", "c::LiteralText", s"c::LiteralText(${string(v)})", Storage.Literal).asRight
    // an error's field: the core's Preview, decoded only as `Preview::of` could have built it
    case FieldType.Preview => Rs("c::Preview", "c::Previewed", "c::Previewed").asRight
    case FieldType.Ref(q) =>
      models.get(q).toRight(GenError.UnresolvedName(rule.module, q.name)).flatMap {
        case ModelRule.Alias(_) if resolving(q) => outside(rule, ProfileRefusal.AliasCycle(q)).asLeft
        case ModelRule.Alias(target) =>
          rs(q, target, resolving + q, from)
            .flatMap(r => element(rule, r).as(Rs(path(from, q, typeName(q)), r.codecType, path(from, q, constName(q)))))
        case _ =>
          val n = path(from, q, typeName(q))
          Rs(n, s"c::ModelOf<$n>", s"c::ModelOf::<$n>::NEW").asRight
      }
    case FieldType.TextMap(value) =>
      rs(rule, value, resolving, from).flatMap(v =>
        element(rule, v).as(Rs(s"BTreeMap<String, ${v.tpe}>", s"c::TextMapOf<${v.codecType}>", s"c::TextMapOf(${v.codec})"))
      )
    case FieldType.Vec(e, min, max) =>
      rs(rule, e, resolving, from).flatMap(v =>
        element(rule, v).as(
          Rs(
            s"Vec<${v.tpe}>",
            s"c::VecOf<${v.codecType}>",
            s"c::VecOf { element: ${v.codec}, min: $min, max: ${max.fold("None")(m => s"Some($m)")} }"
          )
        )
      )
  }

  /** Literals carry no data, so they only make sense as required record fields. */
  private def element(rule: QName, r: Rs): Either[GenError, Unit] =
    Either.cond(r.storage == Storage.Data, (), outside(rule, ProfileRefusal.LiteralOutsideRecord))

  /** A rule's doc comment: where it is defined (and `more`), then its CDDL comment. */
  private def doc(rule: QName, more: String = ""): String =
    (s"/// `${rule.name}` (`shared/schemas/${rule.module}.cddl`).$more" +: Vector(lines(CanonicalEmitter.paragraph(docs(rule)), ""))
      .filter(_.nonEmpty))
      .mkString("\n")

  /** Rust doc comment lines at `indent`, one per line: brackets escaped, so prose never reads as an intra-doc link. */
  private def lines(text: Vector[String], indent: String): String =
    text.map(l => if (l.isEmpty) s"$indent///" else s"$indent/// ${l.replace("[", "\\[").replace("]", "\\]")}").mkString("\n")

  /** Documentation from the schema when it has some, else `fallback` (written as is: it may hold an intra-doc link). */
  private def documented(text: Vector[String], fallback: String, indent: String): String =
    if (text.isEmpty) s"$indent/// $fallback" else lines(text, indent)

  private final case class Field(key: String, name: String, rs: Rs, optional: Boolean, boxed: Boolean, doc: Vector[String])

  private def fields(rule: QName, profiled: Vector[ProfileField]): Either[GenError, Vector[Field]] =
    profiled.traverse { f =>
      rs(rule, f.tpe, Set.empty, rule.module).flatMap { r =>
        val boxed = f.tpe match {
          case FieldType.Ref(q) => reaches(q, rule)
          case _                => false
        }
        if (r.storage == Storage.Literal && f.optional) outside(rule, ProfileRefusal.OptionalLiteral(f.key)).asLeft
        else
          Field(
            f.key,
            fieldName(f.key),
            if (boxed) Rs(s"Box<${r.tpe}>", s"c::Boxed<${r.codecType}>", s"c::Boxed(${r.codec})") else r,
            f.optional,
            boxed,
            f.doc
          ).asRight
      }
    }.flatMap { fs =>
      fs.groupBy(_.name)
        .toVector
        .sortBy(_._1)
        .collectFirst { case (n, xs) if xs.size > 1 => GenError.NameClash(rule.toString, n, xs.map(_.key)) }
        .toLeft(fs)
    }

  private def record(rule: QName, profiled: Vector[ProfileField]): Either[GenError, String] =
    fields(rule, profiled).map { fs =>
      val n = typeName(rule)
      val data = fs.filter(_.rs.storage == Storage.Data)
      val struct =
        if (data.isEmpty) s"pub struct $n;"
        else
          s"pub struct $n {\n${data.map { f =>
              val t = if (f.optional) s"Option<${f.rs.tpe}>" else f.rs.tpe
              s"${documented(f.doc, s"The `${string(f.key).drop(1).dropRight(1)}` entry.", "    ")}\n    pub ${f.name}: $t,"
            }.mkString("\n")}\n}"
      val enc = fs.map { f =>
        if (f.rs.storage == Storage.Literal) s"            c::field(${string(f.key)}, &${f.rs.codec}, &(), inner)?,"
        else if (f.optional) s"            c::optional_field(${string(f.key)}, &${f.rs.codec}, self.${f.name}.as_ref(), inner)?,"
        else s"            c::field(${string(f.key)}, &${f.rs.codec}, &self.${f.name}, inner)?,"
      }.mkString("\n")
      val keys = fs.map(f => string(f.key)).mkString(", ")
      val dec = fs.zipWithIndex.map {
        case (f, i) =>
          val call = s"fields.${if (f.optional) "optional" else "required"}(${string(f.key)}, &${f.rs.codec})?"
          if (f.rs.storage == Storage.Literal) s"        $call;" else s"        let f$i = $call;"
      }.mkString("\n")
      val build =
        if (data.isEmpty) "Self"
        else s"Self { ${fs.zipWithIndex.collect { case (f, i) if f.rs.storage == Storage.Data => s"${f.name}: f$i" }.mkString(", ")} }"
      val decodeBody =
        if (fs.isEmpty) s"        c::Fields::of(value, &[]).map(|_| Self)"
        else s"        let fields = c::Fields::of(value, &[$keys])?;\n$dec\n        Ok($build)"
      s"""${doc(rule)}
         |#[derive(Clone, Debug, PartialEq, Eq)]
         |$struct
         |
         |impl c::Model for $n {
         |    fn to_value_at(&self, depth: usize) -> Result<c::Value, c::CanonicalError> {
         |        let inner = c::nested(depth)?;
         |        c::record([
         |$enc
         |        ])
         |    }
         |
         |    fn from_value(value: &c::Value) -> Result<Self, c::DecodeFailure> {
         |$decodeBody
         |    }
         |}
         |""".stripMargin.replace(
        "        let inner = c::nested(depth)?;\n        c::record([\n\n        ])",
        "        c::nested(depth)?;\n        c::record([])"
      )
    }

  private def enumeration(rule: QName, cases: Vector[(String, BigInt)]): Either[GenError, String] =
    cases.find { case (_, v) => v < Profile.IntMin || v > Profile.IntMax }.fold {
      val n = typeName(rule)
      val names = cases.map { case (l, v) => (CanonicalEmitter.pascal(l), l, v) }
      val select = s"c::enum_case(value, &[${names.map { case (_, _, v) => number(v) }.mkString(", ")}], ${string(n)})?"
      val decodeCase = names match {
        case Vector((cn, _, _)) => s"        $select;\n        Ok(Self::$cn)"
        case _                  => s"        Ok(match $select {\n${arms(names.map { case (cn, _, _) => s"Self::$cn" })}\n        })"
      }
      names.collectFirst { case (cn, _, _) if reserved(cn) => GenError.ReservedName(rule.toString, Language.Rust, cn) }.toLeft {
        s"""${doc(rule)}
         |#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
         |pub enum $n {
         |${names.map { case (cn, l, v) => s"    /// `$l`, written as $v.\n    $cn," }.mkString("\n")}
         |}
         |
         |impl $n {
         |    /// The integer this case is written as.
         |    pub const fn wire(self) -> i128 {
         |        match self {
         |${names.map { case (cn, _, v) => s"            Self::$cn => ${number(v)}," }.mkString("\n")}
         |        }
         |    }
         |}
         |
         |impl c::Model for $n {
         |    fn to_value_at(&self, _depth: usize) -> Result<c::Value, c::CanonicalError> {
         |        Ok(c::Value::int(self.wire()))
         |    }
         |
         |    fn from_value(value: &c::Value) -> Result<Self, c::DecodeFailure> {
         |        // G3: an integer, of any width, that is no case is refused as UnknownEnumInteger, by its bit length
         |${decodeCase}
         |    }
         |}
         |""".stripMargin
      }
    } { case (l, _) => outside(rule, ProfileRefusal.EnumerationCaseOutOfRange(l)).asLeft }

  private def union(
    rule:    QName,
    alts:    Vector[UnionAlternative],
    texts:   Vector[String],
    choices: Vector[TextChoice]
  ): Either[GenError, String] = {
    val n = typeName(rule)
    val recordVariants = alts.map(a => typeName(a.rule) -> path(rule.module, a.rule, typeName(a.rule)))
    val textVariants = texts.map(t => CanonicalEmitter.pascal(t) -> t)
    // a named choice of texts is one variant holding its enum; each of its texts selects that variant
    val choiceVariants = choices.map(ch => (typeName(ch.rule), path(rule.module, ch.rule, typeName(ch.rule)), ch.texts))
    val choiceTexts = choiceVariants.zip(choices).flatMap { case ((v, t, ts), ch) => ts.zip(ch.names).map((x, m) => (v, s"$t::$m", x)) }
    // each variant with the alternative it comes from: a rule name, or a text literal as written in CDDL
    val sources =
      alts.map(a => typeName(a.rule) -> a.rule.name) ++ texts.map(t => CanonicalEmitter.pascal(t) -> CanonicalEmitter.literal(t)) ++
      choices.map(ch => typeName(ch.rule) -> ch.rule.name)
    val problem = sources
      .groupBy(_._1)
      .toVector
      .sortBy(_._1)
      .collectFirst { case (v, xs) if xs.size > 1 => GenError.NameClash(rule.toString, v, xs.map(_._2)) }
      .orElse(sources.collectFirst {
        case (v, s) if !Profile.isIdentifier(v) => outside(rule, ProfileRefusal.InvalidAlternativeName(s))
      })
      .orElse(sources.collectFirst { case (v, _) if reserved(v) => GenError.ReservedName(rule.toString, Language.Rust, v) })
    problem.toLeft {
      val variants = recordVariants.map { case (v, t) => s"    /// A [`$t`].\n    $v($t)," } ++
        textVariants.map { case (v, t) => s"    /// The text `${string(t).drop(1).dropRight(1)}`.\n    $v," } ++
        choiceVariants.map { case (v, t, _) => s"    /// A [`$t`].\n    $v($t)," }
      val enc = recordVariants.map { case (v, _) => s"            Self::$v(a) => c::Model::to_value_at(a, depth)," } ++
        textVariants.map { case (v, t) => s"            Self::$v => Ok(c::Value::text(${string(t)}))," } ++
        choiceVariants.map { case (v, _, _) => s"            Self::$v(a) => c::Model::to_value_at(a, depth)," }
      def keys(s: Set[String]) = s"&[${s.toList.sorted.map(string).mkString(", ")}]"
      val records = alts.map(a => s"(${keys(a.required)}, ${keys(a.allowed)})").mkString(", ")
      // the selector gives only indices of the alternatives it is given, records first: the last one is the default
      val decodes = recordVariants.map { case (v, t) => s"<$t as c::Model>::from_value(value).map(Self::$v)" } ++
        textVariants.map { case (v, _) => s"Ok(Self::$v)" } ++ choiceTexts.map { case (v, c, _) => s"Ok(Self::$v($c))" }
      val select =
        s"c::select_alternative(value, &[$records], &[${(texts ++ choiceTexts.map(_._3)).map(string).mkString(", ")}])?"
      // a choice of one (the kinds of a family of one kind) is that one once selected: no one-armed match
      val decodeBody = decodes match {
        case Vector(only) => s"        $select;\n        $only"
        case _            => s"        match $select {\n${arms(decodes)}\n        }"
      }
      val values = textVariants.map { case (v, _) => s"Self::$v" } ++ choiceTexts.map { case (v, c, _) => s"Self::$v($c)" }
      // a choice lists its text alternatives, so a test can ask for something of each (a vector row per kind): all of
      // them (`ALL`) when they are all it has, or `TEXTS` beside its records
      val (listName, listDoc) =
        if (recordVariants.isEmpty) ("ALL", "Every alternative") else ("TEXTS", "Every text alternative (not the records)")
      // a choice of texts alone (an error's kinds) also gives each text's position in `ALL`: a binding finds a kind's
      // class by it (Python's `CLASSES`), never by the text
      val index = Option
        .when(recordVariants.isEmpty && choiceVariants.isEmpty)(
          s"""
             |
             |    /// This alternative's position in [`Self::ALL`].
             |    pub const fn index(self) -> usize {
             |        match self {
             |${textVariants.zipWithIndex.map { case ((v, _), i) => s"            Self::$v => $i," }.mkString("\n")}
             |        }
             |    }""".stripMargin
        )
        .getOrElse("")
      val all = Option
        .when(values.nonEmpty)(
          s"""
             |impl $n {
             |    /// $listDoc, in schema order.
             |    pub const $listName: [Self; ${values.size}] = [${values.mkString(", ")}];$index
             |}
             |""".stripMargin
        )
        .getOrElse("")
      // a choice of texts alone shows as its text, as written
      val display = Option
        .when(recordVariants.isEmpty)(
          s"""
             |impl core::fmt::Display for $n {
             |    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
             |        match self {
             |${(textVariants.map { case (v, t) => s"            Self::$v => f.write_str(${string(t)})," } ++
            choiceVariants.map { case (v, _, _) => s"            Self::$v(a) => core::fmt::Display::fmt(a, f)," }).mkString("\n")}
             |        }
             |    }
             |}
             |""".stripMargin
        )
        .getOrElse("")
      s"""${doc(rule)}
         |#[derive(${if (recordVariants.isEmpty) "Clone, Copy, Debug, PartialEq, Eq, Hash" else "Clone, Debug, PartialEq, Eq"})]
         |pub enum $n {
         |${variants.mkString("\n")}
         |}
         |
         |impl c::Model for $n {
         |    fn to_value_at(&self, ${
          if (recordVariants.isEmpty && choiceVariants.isEmpty) "_depth" else "depth"
        }: usize) -> Result<c::Value, c::CanonicalError> {
         |        match self {
         |${enc.mkString("\n")}
         |        }
         |    }
         |
         |    fn from_value(value: &c::Value) -> Result<Self, c::DecodeFailure> {
         |$decodeBody
         |    }
         |}
         |$all$display""".stripMargin
    }
  }

  /** Whether a field type renders with `Display` (text, integers, a preview, a choice of texts, a family) rather than `Debug` (an array, a record). */
  @scala.annotation.tailrec
  private def displayed(t: FieldType): Boolean = t match {
    case FieldType.Ref(q) =>
      models.get(q) match {
        case Some(ModelRule.Alias(target)) => displayed(target)
        // a choice of texts shows as its wire text, a family as its own Display: never a variant's name
        case Some(ModelRule.NamedTexts(_))             => true
        case Some(ModelRule.Union(alternatives, _, _)) => alternatives.isEmpty
        case Some(ModelRule.ErrorFamily(_, _))         => true
        case _                                         => false
      }
    case FieldType.Vec(_, _, _) => false
    case _                      => true
  }

  /** `match` arms for alternatives `0..n`, each its expression: the last is `_`, every index past the others. */
  private def arms(bodies: Vector[String]): String =
    bodies.zipWithIndex.map { case (b, i) => s"            ${if (i == bodies.size - 1) "_" else i.toString} => $b," }.mkString("\n")

  /** An enum with a variant per kind (struct variants for kinds with fields), its `kind()`, `Display` and `Error`. */
  private def errorFamily(rule: QName, kinds: QName, cases: Vector[ErrorCase]): Either[GenError, String] = {
    val n = typeName(rule)
    val k = path(rule.module, kinds, typeName(kinds))
    cases.collectFirst { case c if reserved(c.kind) => GenError.ReservedName(rule.toString, Language.Rust, c.kind) }
      .toLeft(())
      .flatMap(_ => cases.traverse(c => fields(rule, c.fields).map(c -> _)))
      .map { withFields =>
        def escaped(text: String) = string(text).drop(1).dropRight(1).replace("{", "{{").replace("}", "}}")
        val variants = withFields.map {
          case (c, fs) =>
            val body =
              if (fs.isEmpty) ""
              else
                s" {\n${fs
                    .zip(c.fields)
                    .map { (f, p) =>
                      s"${documented(p.doc, s"Its `${string(f.key).drop(1).dropRight(1)}`.", "        ")}\n        ${f.name}: ${
                          if (f.optional) s"Option<${f.rs.tpe}>" else f.rs.tpe
                        },"
                    }
                    .mkString("\n")}\n    }"
            s"${documented(c.doc, s"The kind `${c.kind}`.", "    ")}\n    ${c.kind}$body,"
        }
        val kindArms = withFields.map {
          case (c, fs) => s"            Self::${c.kind}${if (fs.isEmpty) "" else " { .. }"} => $k::${c.member},"
        }
        val displayArms = withFields.map {
          case (c, Vector()) => s"            Self::${c.kind} => f.write_str(${string(c.kind)}),"
          case (c, fs) =>
            val bindings = fs.zipWithIndex.map { case (f, i) => s"${f.name}: a$i" }.mkString(", ")
            val shown = fs.zipWithIndex.map {
              case (f, i) =>
                val spec = if (!f.optional && displayed(c.fields.find(_.key == f.key).fold[FieldType](FieldType.Text)(_.tpe))) "" else ":?"
                s"${escaped(f.key)}: {a$i$spec}"
            }
            s"""            Self::${c.kind} { $bindings } => write!(f, "${c.kind} (${shown.mkString(", ")})"),"""
        }
        // a kind that is only another family wraps it: `?` lifts the inner error (Rust's orphan rule keeps the
        // conversion beside both types, so it is generated), unless two kinds wrap the same family
        val wrapping = withFields.collect {
          case (c, Vector(f)) if !f.optional && !f.boxed && c.fields.exists(p => family(p.tpe)) => (c, f)
        }
        val froms = wrapping.groupBy(_._2.rs.tpe).toVector.sortBy(_._1).collect {
          case (inner, Vector((c, f))) =>
            s"""
               |impl From<$inner> for $n {
               |    fn from(${f.name}: $inner) -> Self {
               |        Self::${c.kind} { ${f.name} }
               |    }
               |}
               |""".stripMargin
        }
        // the codec: a map of the kind's "kind" and fields, each variant's fields bound as a0.. (a field may be named like
        // a local), decoded by its kind first
        val encodeArms = withFields.map {
          case (c, fs) =>
            val bind = if (fs.isEmpty) "" else s" { ${fs.zipWithIndex.map { case (f, i) => s"${f.name}: a$i" }.mkString(", ")} }"
            val entries = s"c::field(\"kind\", &c::LiteralText(${string(c.kind)}), &(), inner)?" +: fs.zipWithIndex.map {
              case (f, i) =>
                if (f.optional) s"c::optional_field(${string(f.key)}, &${f.rs.codec}, a$i.as_ref(), inner)?"
                else s"c::field(${string(f.key)}, &${f.rs.codec}, a$i, inner)?"
            }
            s"            Self::${c.kind}$bind => c::record([\n${entries.map(e => s"                $e,").mkString("\n")}\n            ]),"
        }
        // each kind's decoding, as its statements at `indent` and its result
        def decoding(c: ErrorCase, fs: Vector[Field], indent: String): (Vector[String], String) = {
          val keys = ("kind" +: fs.map(_.key)).map(string).mkString(", ")
          if (fs.isEmpty) (Vector.empty, s"c::Fields::of(value, &[$keys]).map(|_| Self::${c.kind})")
          else {
            val reads = fs.zipWithIndex.map {
              case (f, i) => s"${indent}let f$i = fields.${if (f.optional) "optional" else "required"}(${string(f.key)}, &${f.rs.codec})?;"
            }
            val build = fs.zipWithIndex.map { case (f, i) => s"${f.name}: f$i" }.mkString(", ")
            (s"${indent}let fields = c::Fields::of(value, &[$keys])?;" +: reads, s"Ok(Self::${c.kind} { $build })")
          }
        }
        val kindTexts = cases.map(c => string(c.kind)).mkString(", ")
        val kindOf = s"c::kind_of(value, &[$kindTexts])?"
        // a family of one kind is that kind once its kind is read: no one-armed match
        val decodeBody = withFields match {
          case Vector((c, fs)) =>
            val (statements, result) = decoding(c, fs, "        ")
            (s"        $kindOf;" +: statements :+ s"        $result").mkString("\n")
          case _ =>
            val bodies = withFields.map {
              case (c, fs) =>
                decoding(c, fs, "                ") match {
                  case (Vector(), result)   => result
                  case (statements, result) => s"{\n${statements.mkString("\n")}\n                $result\n            }"
                }
            }
            s"        match $kindOf {\n${arms(bodies)}\n        }"
        }
        s"""${doc(rule, s" An error family: its kinds are [`$k`].")}
           |#[derive(Clone, Debug, PartialEq, Eq)]
           |pub enum $n {
           |${variants.mkString("\n")}
           |}
           |
           |impl $n {
           |    /// This error's kind.
           |    pub const fn kind(&self) -> $k {
           |        match self {
           |${kindArms.mkString("\n")}
           |        }
           |    }
           |}
           |
           |impl core::fmt::Display for $n {
           |    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
           |        match self {
           |${displayArms.mkString("\n")}
           |        }
           |    }
           |}
           |
           |impl core::error::Error for $n {}
           |
           |impl c::Model for $n {
           |    fn to_value_at(&self, depth: usize) -> Result<c::Value, c::CanonicalError> {
           |        let inner = c::nested(depth)?;
           |        match self {
           |${encodeArms.mkString("\n")}
           |        }
           |    }
           |
           |    fn from_value(value: &c::Value) -> Result<Self, c::DecodeFailure> {
           |$decodeBody
           |    }
           |}
           |${froms.mkString}""".stripMargin
      }
  }

  /** A fieldless enum named by the members' rules, each written as its text: `wire()`, `from_wire`, `ALL`. */
  private def namedTexts(rule: QName, members: Vector[NamedText]): Either[GenError, String] = {
    val n = typeName(rule)
    members.collectFirst { case m if m.name == "Self" => GenError.ReservedName(rule.toString, Language.Rust, m.name) }.toLeft {
      val variants =
        members.map(m => s"${documented(m.doc, s"The text `${string(m.text).drop(1).dropRight(1)}`.", "    ")}\n    ${m.name},")
      s"""${doc(rule)}
         |#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
         |pub enum $n {
         |${variants.mkString("\n")}
         |}
         |
         |impl $n {
         |    /// Every member, in schema order.
         |    pub const ALL: [Self; ${members.size}] = [${members.map(m => s"Self::${m.name}").mkString(", ")}];
         |
         |    /// This member's position in [`Self::ALL`]: a binding finds an error kind's class by it, never by its text.
         |    pub const fn index(self) -> usize {
         |        match self {
         |${members.zipWithIndex.map { case (m, i) => s"            Self::${m.name} => $i," }.mkString("\n")}
         |        }
         |    }
         |
         |    /// The text this member is written as.
         |    pub const fn wire(self) -> &'static str {
         |        match self {
         |${members.map(m => s"            Self::${m.name} => ${string(m.text)},").mkString("\n")}
         |        }
         |    }
         |
         |    /// The member written as `wire`, if any.
         |    pub fn from_wire(wire: &str) -> Option<Self> {
         |        match wire {
         |${members.map(m => s"            ${string(m.text)} => Some(Self::${m.name}),").mkString("\n")}
         |            _ => None,
         |        }
         |    }
         |}
         |
         |impl core::fmt::Display for $n {
         |    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
         |        f.write_str(self.wire())
         |    }
         |}
         |
         |impl c::Model for $n {
         |    fn to_value_at(&self, _depth: usize) -> Result<c::Value, c::CanonicalError> {
         |        Ok(c::Value::text(self.wire()))
         |    }
         |
         |    fn from_value(value: &c::Value) -> Result<Self, c::DecodeFailure> {
         |        Ok(match c::select_alternative(value, &[], &[${members.map(m => string(m.text)).mkString(", ")}])? {
         |${arms(members.map(m => s"Self::${m.name}"))}
         |        })
         |    }
         |}
         |""".stripMargin
    }
  }

  private def alias(rule: QName, t: FieldType): Either[GenError, String] =
    rs(rule, t, Set(rule), rule.module).flatMap(r => element(rule, r).as(r)).map { r =>
      s"""${doc(rule)}
         |pub type ${typeName(rule)} = ${r.tpe};
         |
         |/// The codec of [`${typeName(rule)}`].
         |pub const ${constName(rule)}: ${r.codecType} = ${r.codec};
         |""".stripMargin
    }

  private def constant(rule: QName, v: BigInt): String =
    s"""${doc(rule)}
       |pub const ${constName(rule)}: u64 = ${number(v)};
       |""".stripMargin

  /**
   * The module's constants in the narrower integer types, one submodule per type (`as_usize::MAX_DEPTH`), each holding
   * the constants that fit it: a site that needs another type than `u64` takes the value without a cast, and one that
   * does not fit is not there, so using it does not compile. `usize` holds what fits 32 bits, on every target.
   */
  private def narrowed(constants: Vector[(QName, BigInt)]): Vector[String] =
    NarrowTypes.flatMap {
      case (tpe, max) =>
        val fitting = constants.filter(_._2 <= max)
        Option.when(fitting.nonEmpty) {
          val items = fitting.map {
            case (q, v) => s"    /// [`super::${constName(q)}`] as a `$tpe`.\n    pub const ${constName(q)}: $tpe = ${number(v)};"
          }
          s"""/// The constants that fit a `$tpe`.
           |pub mod as_$tpe {
           |${items.mkString("\n\n")}
           |}
           |""".stripMargin
        }
    }

  /** The source of one module. */
  /**
   * The first name this module would declare twice, or declare over a reserved name: types (and unit structs, which
   * are values too) and codec constants each share a namespace, and must not shadow what the generated code refers to
   * (`String`, `Vec`, `Result`, ...) or be a keyword (`Self`, or a module named `type`).
   */
  private def namespaceClash(name: String, rules: Vector[(QName, ModelRule)]): Option[GenError] = {
    def literal(t: FieldType) = t match {
      case FieldType.LitInt(_) | FieldType.LitText(_) => true
      case _                                          => false
    }
    val types = rules.map { case (q, _) => typeName(q) -> q.name }
    val values = rules.collect {
      case (q, ModelRule.Alias(_) | ModelRule.Constant(_))             => constName(q) -> q.name
      case (q, ModelRule.Record(fs)) if fs.forall(f => literal(f.tpe)) => typeName(q)  -> q.name
    }
    def duplicate(names: Vector[(String, String)]): Option[GenError] =
      names.groupBy(_._1).toVector.sortBy(_._1).collectFirst { case (n, xs) if xs.size > 1 => GenError.NameClash(name, n, xs.map(_._2)) }
    def reservedIn(names: Vector[(String, String)]): Option[GenError] =
      names.collectFirst { case (n, _) if reserved(n) => GenError.ReservedName(name, Language.Rust, n) }
    val segment = CanonicalEmitter.packageSegment(name)
    Option
      .when(keywords(segment) || segment == "c")(GenError.ReservedName(name, Language.Rust, segment))
      .orElse(duplicate(types))
      .orElse(duplicate(values))
      .orElse(reservedIn(types))
      .orElse(reservedIn(values))
  }

  def module(name: String): Either[GenError, String] = {
    val rules = models.toVector.collect { case (q, m) if q.module == name => q -> m }.sortBy(_._1.name)
    namespaceClash(name, rules).toLeft(()).flatMap { _ =>
      rules.traverse {
        case (q, ModelRule.Record(fs))             => record(q, fs).map(Some(_))
        case (q, ModelRule.Enumeration(cs))        => enumeration(q, cs).map(Some(_))
        case (q, ModelRule.Union(as, texts, cs))   => union(q, as, texts, cs).map(Some(_))
        case (q, ModelRule.ErrorFamily(ks, cases)) => errorFamily(q, ks, cases).map(Some(_))
        case (q, ModelRule.Alias(t))               => alias(q, t).map(Some(_))
        case (q, ModelRule.Constant(v))            => Some(constant(q, v)).asRight
        case (_, ModelRule.PreviewType)            => None.asRight
        case (q, ModelRule.NamedTexts(ms))         => namedTexts(q, ms).map(Some(_))
        case (_, ModelRule.TextMember(_))          => None.asRight
      }.map { bodies =>
        val constants = rules.collect { case (q, ModelRule.Constant(v)) => q -> v }
        val code = (bodies.flatten ++ narrowed(constants)).mkString("\n")
        // imports follow the code itself: doc comments and string literals removed, then whole identifiers only, so
        // a type named `ByteString` does not import `String`
        val body = code.linesIterator.filterNot(_.trim.startsWith("//")).mkString("\n").replaceAll("\"(\\\\.|[^\"\\\\])*\"", "\"\"")
        val imports = List(
          "alloc::boxed::Box"            -> "Box",
          "alloc::collections::BTreeMap" -> "BTreeMap",
          "alloc::string::String"        -> "String",
          "alloc::vec::Vec"              -> "Vec"
        ).collect { case (i, used) if s"(?<![A-Za-z0-9_:])$used\\b".r.findFirstIn(body).isDefined => s"use $i;" } ++
          Option.when(body.contains("c::"))("use crate::codec as c;")
        s"""//! GENERATED by models-gen from `shared/schemas/$name.cddl`. Do not edit.
           |
           |${imports.map(_ + "\n").mkString}${if (imports.isEmpty) "" else "\n"}$code""".stripMargin
      }
    }
  }

  /** `generated/mod.rs`, declaring every module. */
  def index(modules: Vector[String]): String =
    s"""//! The wire models of `shared/schemas`, one module per schema file. GENERATED by models-gen. Do not edit.
       |
       |// the schemas' comments are prose, which names kinds and types without code spans; a large family's codec is one
       |// long function, and a family or choice of two decodes by a two-armed match on the selector's index
       |#![allow(clippy::doc_markdown, clippy::too_many_lines, clippy::single_match_else)]
       |
       |${modules.sorted.map(m => s"pub mod ${CanonicalEmitter.packageSegment(m)};").mkString("\n")}
       |""".stripMargin
}

object RustEmitter {

  // scalafix:off DisableSyntax.noTry
  /** Rust 2024 keywords, strict and reserved. */
  private val keywords = Set(
    "abstract",
    "as",
    "async",
    "await",
    "become",
    "box",
    "break",
    "const",
    "continue",
    "crate",
    "do",
    "dyn",
    "else",
    "enum",
    "extern",
    "false",
    "final",
    "fn",
    "for",
    "gen",
    "if",
    "impl",
    "in",
    "let",
    "loop",
    "macro",
    "match",
    "mod",
    "move",
    "mut",
    "override",
    "priv",
    "pub",
    "ref",
    "return",
    "self",
    "Self",
    "static",
    "struct",
    "super",
    "trait",
    "true",
    "try",
    "type",
    "typeof",
    "unsafe",
    "unsized",
    "use",
    "virtual",
    "where",
    "while",
    "yield"
  )
  // scalafix:on DisableSyntax.noTry

  /** Keywords that cannot be raw identifiers. */
  private val unrawable = Set("crate", "self", "Self", "super")

  /** The narrower types a constant is also given in, with the largest value each holds on every target. */
  private val NarrowTypes: Vector[(String, BigInt)] =
    Vector("u16" -> BigInt(65535), "u32" -> BigInt("4294967295"), "usize" -> BigInt("4294967295"))

  /** Names the generated code refers to, which a generated type or constant must not shadow. */
  private val reserved = Set("Self", "Box", "BTreeMap", "String", "Vec", "Option", "Result", "Some", "None", "Ok", "Err")

  private[modelsgen] def snakeWords(s: String): List[String] =
    s.replaceAll("([a-z0-9])([A-Z])", "$1_$2").split("[-_ .]+").toList.filter(_.nonEmpty).map(_.toLowerCase)

  /** A wire key as a Rust field name: `contentHash` is `content_hash`, `type` is `r#type`. */
  def fieldName(key: String): String = {
    val snake = snakeWords(key) match {
      case Nil   => "_"
      case words => words.mkString("_")
    }
    if (unrawable(snake)) s"${snake}_" else if (keywords(snake)) s"r#$snake" else snake
  }

  def constName(q: QName): String = snakeWords(q.name).mkString("_").toUpperCase

  def patternName(pattern: String): String = pattern match {
    case "([0-9a-f]{2})*"   => "Hex"
    case "0x([0-9a-f]{2})*" => "Hex0x"
    case "0|[1-9][0-9]*"    => "Decimal"
    case _                  => "StateKey"
  }

  /** A Rust string literal. */
  def string(s: String): String =
    "\"" + s.flatMap {
      case '"'          => "\\\""
      case '\\'         => "\\\\"
      case '\n'         => "\\n"
      case '\r'         => "\\r"
      case '\t'         => "\\t"
      case c if c < ' ' => f"\\u{${c.toInt}%x}"
      case c            => c.toString
    } + "\""

  /** A decimal literal with `_` every three digits (clippy's `unreadable_literal`). */
  def number(n: BigInt): String = {
    val digits = n.abs.toString
    val grouped = if (digits.length <= 4) digits else digits.reverse.grouped(3).mkString("_").reverse
    if (n.signum < 0) s"-$grouped" else grouped
  }

  def bigBound(n: BigInt): String = {
    val magnitude = n.abs.toByteArray.dropWhile(_ == 0).map(b => f"0x${b & 0xff}%02x").mkString(", ")
    s"c::BigBound { negative: ${n.signum < 0}, magnitude: &[$magnitude] }"
  }

  def bound(hi: Int): String = if (hi == Int.MaxValue) "None" else s"Some($hi)"
}
