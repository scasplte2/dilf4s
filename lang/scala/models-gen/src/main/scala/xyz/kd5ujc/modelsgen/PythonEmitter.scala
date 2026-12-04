package xyz.kd5ujc.modelsgen

import cats.syntax.all._

/**
 * Emits the error families of the dilf4s canonical profile ([[Profile]]) as Python, the package `dilf4s.errors` of
 * `lang/python`. Python binds Rust, so only the families are emitted, which the binding builds from Rust's errors:
 *
 *   - a family is a module named like it without `-error`, in lowercase snake_case (`merkle-error` is `merkle`): a
 *     frozen, final dataclass per kind, holding that kind's fields and its `kind` literal; the family's `Kind` literal
 *     of its kinds, in order; the family, the union of its kinds; and `CLASSES`, every kind's class in the family's
 *     order, which the binding indexes by the position of a kind in Rust's kind enum (`index()`), never by the kind's
 *     text
 *   - a field is named as the Rust emitter names it, a Python keyword with a trailing `_` (`from_`), so the binding
 *     passes Rust's field names; it is an `int` (every integer, of any width), a `bool`, a `str` (a pattern), the SDK's
 *     `Preview`, another family (`module.Family`), a closed type's `Literal` alias, or a `tuple` of one of these (a
 *     bounded array), through aliases
 *   - a closed type a field names (a choice of texts, named texts, or an enumeration, by its labels) is a `Literal`
 *     alias in the module of the first family, in schema order, whose fields name it
 *   - `__init__.py` imports every module and lists them by family in `FAMILIES`
 *
 * Every name is checked, so no module shadows or rebinds a name: two declarations of one name, a declaration, module
 * or attribute that Python keeps or that a module, its classes' annotations or the package refers to, and an attribute
 * every class inherits are each a typed [[GenError]]. The output is what ruff formats, at 120 columns, its prose
 * wrapped as Python's `textwrap` (3.13 on) wraps it; a declaration whose line ruff would rewrite is refused.
 */
final class PythonEmitter(
  models:   Map[QName, ModelRule],
  docs:     QName => Vector[String] = _ => Vector.empty,
  declared: Vector[QName] = Vector.empty
) {

  import PythonEmitter._

  private def outside(rule: QName, what: ProfileRefusal): GenError =
    GenError.Unsupported(rule.toString, UnsupportedFeature.OutsideProfile(ProfileRefusal.ForLanguage(Language.Python, what)))

  /** Every family with its kinds' model, in schema order (`declared`), then any family `declared` does not list, by name. */
  private val families: Vector[(QName, Vector[ErrorCase])] = {
    val all = models.toVector.collect { case (q, ModelRule.ErrorFamily(_, cases)) => q -> cases }
    val position = declared.zipWithIndex.toMap
    all.sortBy { case (q, _) => (position.getOrElse(q, declared.size), q.toString) }
  }

  /** A field's type, its home module (the family's) and what it needs: other modules, and the SDK's `Preview`. */
  private final case class Annotation(text: String, modules: Set[String] = Set.empty, preview: Boolean = false)

  /** The closed type a field type names, through bounded arrays and aliases: what a `Literal` alias is declared for. */
  private def closed(t: FieldType, seen: Set[QName]): Option[QName] = t match {
    case FieldType.Vec(element, _, _) => closed(element, seen)
    case FieldType.Ref(q) if seen(q)  => None
    case FieldType.Ref(q) =>
      models.get(q).flatMap {
        case ModelRule.Union(Vector(), _, _) | ModelRule.NamedTexts(_) | ModelRule.Enumeration(_) => Some(q)
        case ModelRule.Alias(target)                                                              => closed(target, seen + q)
        case _                                                                                    => None
      }
    case _ => None
  }

  /** Each closed type's home module, in the order the families' fields first name them. */
  private val homes: Vector[(QName, String)] =
    families.flatMap { case (q, cases) => cases.flatMap(_.fields.flatMap(f => closed(f.tpe, Set.empty).map(_ -> moduleOf(q.name)))) }
      .foldLeft(Vector.empty[(QName, String)]) { case (acc, (q, m)) => if (acc.exists(_._1 == q)) acc else acc :+ (q -> m) }

  private val homeOf: Map[QName, String] = homes.toMap

  /** A closed type's texts, as its `Literal` lists them: a choice's own texts, then those of each choice it names. */
  private def texts(q: QName): Vector[String] = models.get(q) match {
    case Some(ModelRule.Union(_, own, choices)) => own ++ choices.flatMap(_.texts)
    case Some(ModelRule.NamedTexts(members))    => members.map(_.text)
    case Some(ModelRule.Enumeration(cases))     => cases.map(_._1)
    case _                                      => Vector.empty
  }

  /** `name` from module `module`, as module `home` refers to it. */
  private def named(name: String, module: String, home: String): Annotation =
    if (module == home) Annotation(name) else Annotation(s"$module.$name", Set(module))

  /** The Python type of family `rule`'s kind `kind`'s field `key`, of type `t`, in module `home`. */
  private def annotation(
    rule: QName,
    kind: String,
    key:  String,
    t:    FieldType,
    home: String,
    seen: Set[QName]
  ): Either[GenError, Annotation] =
    t match {
      case FieldType.Uint | FieldType.Int | FieldType.Nint | FieldType.IntRange(_, _) => Annotation("int").asRight
      case FieldType.Bool                                                             => Annotation("bool").asRight
      case FieldType.Matching(_, _)                                                   => Annotation("str").asRight
      case FieldType.Preview                                                          => Annotation("Preview", preview = true).asRight
      case FieldType.Text | FieldType.SizedText(_, _) => outside(rule, ProfileRefusal.FreeTextInError(kind, key)).asLeft
      case FieldType.Vec(element, _, Some(_)) =>
        annotation(rule, kind, key, element, home, seen).map(a => a.copy(text = s"tuple[${a.text}, ...]"))
      case FieldType.Vec(_, _, None)   => outside(rule, ProfileRefusal.UnboundedErrorArray).asLeft
      case FieldType.Ref(q) if seen(q) => outside(rule, ProfileRefusal.AliasCycle(q)).asLeft
      case FieldType.Ref(q) =>
        models.get(q).toRight(GenError.UnresolvedName(rule.module, q.name)).flatMap {
          case ModelRule.ErrorFamily(_, _) => named(CanonicalEmitter.pascal(q.name), moduleOf(q.name), home).asRight
          case ModelRule.Alias(target)     => annotation(rule, kind, key, target, home, seen + q)
          case ModelRule.Union(Vector(), _, _) | ModelRule.NamedTexts(_) | ModelRule.Enumeration(_) =>
            homeOf.get(q).map(m => named(CanonicalEmitter.pascal(q.name), m, home)).toRight(outside(rule, ProfileRefusal.ErrorField(t)))
          case _ => outside(rule, ProfileRefusal.ErrorField(t)).asLeft
        }
      case other => outside(rule, ProfileRefusal.ErrorField(other)).asLeft
    }

  /** A kind's field: its attribute, its type's annotation (`| None` when optional) and its model. */
  private final case class Typed(attribute: String, annotation: Annotation, field: ProfileField) {
    def text: String = if (field.optional) s"${annotation.text} | None" else annotation.text
  }

  /** A line of family `rule`'s module, if it fits the width ruff formats at, else what declares it, refused. */
  private def fitting(rule: QName, name: String)(line: String): Either[GenError, String] =
    Either.cond(length(line) <= Width, line, outside(rule, ProfileRefusal.LineWidth(name, length(line), Width)))

  /**
   * Kind `c`'s `kind` field, on one line when it fits, else its call's arguments on a line of their own, as ruff
   * formats it.
   */
  private def kindField(rule: QName, c: ErrorCase, helper: Helper): Either[GenError, Vector[String]] = {
    val declared = s"""    kind: Literal["${c.kind}"] = ${helper.name}("""
    val arguments = s"""default="${c.kind}", init=False"""
    val one = s"$declared$arguments)"
    if (length(one) <= Width) Vector(one).asRight
    else Vector(declared, s"        $arguments", "    )").traverse(fitting(rule, c.kind))
  }

  /** Kind `c`'s dataclass, opening with the blank lines before it. */
  private def dataclass(rule: QName, c: ErrorCase, fields: Vector[Typed], helper: Helper): Either[GenError, String] = {
    val attributes = fields.map(t => t.attribute -> fieldDoc(t.attribute, t.field.key, t.field.doc))
    (fields.traverse(t => fitting(rule, t.field.key)(s"    ${t.attribute}: ${t.text}")), kindField(rule, c, helper)).mapN { (typed, kind) =>
      (Vector("", "", "", "@final", "@dataclass(frozen=True, slots=True)", s"class ${c.kind}:") ++
      docstring(comment(c.doc), "    ", attributes) ++
      Vector("") ++ typed ++ kind).mkString("\n")
    }
  }

  /** A field's documentation: an escaped name's keeps its wire key in sight. */
  private def fieldDoc(attr: String, key: String, doc: Vector[String]): String = {
    val text = comment(doc)
    if (attr == plain(key)) text
    else s"${(if (text.isEmpty) "See the schema." else text).reverse.dropWhile(_ == '.').reverse} (wire key `$key`)."
  }

  /** The names module `home` of family `rule` declares, each with what declares it, in order. */
  private def declarations(rule: QName, kinds: Vector[ErrorCase], aliases: Vector[QName]): Vector[(String, String)] =
    aliases.map(a => CanonicalEmitter.pascal(a.name) -> a.name) ++
    Vector(s"${CanonicalEmitter.pascal(rule.name)}Kind" -> s"${rule.name}-kind", CanonicalEmitter.pascal(rule.name) -> rule.name) ++
    kinds.map(c => c.kind -> CanonicalEmitter.literal(c.kind))

  /** The first name module `rule` would declare twice, or declare over a name it refers to or Python keeps. */
  private def nameProblem(rule: QName, declared: Vector[(String, String)]): Option[GenError] =
    declared.collectFirst {
      case (n, _) if declared.count(_._1 == n) > 1 => GenError.NameClash(rule.toString, n, declared.filter(_._1 == n).map(_._2))
    }
      .orElse(declared.collectFirst {
        case (n, _) if ModuleNames(n) || Keywords(n) => GenError.ReservedName(rule.toString, Language.Python, n)
      })
      .orElse(declared.collectFirst { case (n, s) if !Profile.isIdentifier(n) => outside(rule, ProfileRefusal.InvalidMemberIdentifier(s)) })

  /**
   * The first attribute of `typed` that its class's annotations would read for a name the module refers to (a type, an
   * imported module, `dataclasses.field` by another name), or that a class inherits (`mro`, which a dataclass would
   * take as the field's default). No imported module is a name the module declares: a module's name is lowercase, and
   * a declared name begins with a capital.
   */
  private def bindingProblem(rule: QName, modules: Vector[String], typed: Vector[Typed], helper: Helper): Option[GenError] = {
    val referred = AnnotationNames ++ modules ++ (helper match {
      case Helper.Field   => Set.empty[String]
      case Helper.Renamed => Set(Helper.Renamed.name)
    })
    typed.collectFirst {
      case t if Inherited(t.attribute) => outside(rule, ProfileRefusal.InheritedMember(t.field.key))
      case t if referred(t.attribute)  => GenError.ReservedName(rule.toString, Language.Python, t.attribute)
    }
  }

  /** The module of family `rule`, a kind of each of `cases`. */
  private def module(rule: QName, cases: Vector[ErrorCase]): Either[GenError, (String, String)] = {
    val home = moduleOf(rule.name)
    val aliases = homes.collect { case (q, m) if m == home => q }
    val names = declarations(rule, cases, aliases)
    nameProblem(rule, names)
      .toLeft(())
      .flatMap { _ =>
        cases.traverse { c =>
          c.fields.traverse { f =>
            val attr = attribute(f.key)
            annotation(rule, c.kind, f.key, f.tpe, home, Set.empty).flatMap { a =>
              Either.cond(attr != "kind", Typed(attr, a, f), GenError.ReservedName(rule.toString, Language.Python, attr))
            }
          }.flatMap { fs =>
            fs.groupBy(_.attribute)
              .toVector
              .sortBy(_._1)
              .collectFirst {
                case (n, xs) if xs.size > 1 => GenError.NameClash(rule.toString, n, xs.map(_.field.key))
              }
              .toLeft(c -> fs)
          }
        }
      }
      .flatMap { typed =>
        val fields = typed.flatMap(_._2)
        // a field named `field` would read as `dataclasses.field` in its class: the module then imports it by another name
        val helper = if (fields.exists(_.attribute == Helper.Field.name)) Helper.Renamed else Helper.Field
        val modules = fields.flatMap(_.annotation.modules).distinct.sorted(using Natural)
        bindingProblem(rule, modules, fields, helper)
          .toLeft(())
          .flatMap(_ => typed.traverse { case (c, fs) => dataclass(rule, c, fs, helper) })
          .map { classes =>
            val preview = fields.exists(_.annotation.preview)
            val header = Vector(
              Quotes + escaped(s"GENERATED by models-gen from shared/schemas/${rule.module}.cddl (`${rule.name}`). Do not edit."),
              ""
            ) ++ wrap(nonEmpty(comment(docs(rule)), "An error family."), Width).map(escaped) ++ Vector(
              Quotes,
              "",
              // the families refer to each other (a decode reason holds a canonical error, whose type mismatch holds a
              // schema reason, which holds decode reasons' texts): annotations are read only once every module is loaded
              "from __future__ import annotations",
              ""
            ) ++ (helper match {
              case Helper.Field   => Vector("from dataclasses import dataclass, field")
              case Helper.Renamed => Vector("from dataclasses import dataclass", s"from dataclasses import field as ${Helper.Renamed.name}")
            }) ++ Vector("from typing import Final, Literal, TypeAlias, final") ++
              (if (preview) Vector("", "from dilf4s._preview import Preview") else Vector.empty) ++
              (if (modules.isEmpty) Vector.empty else (if (preview) Vector.empty else Vector("")) ++ imported("dilf4s.errors", modules))
            val kindTexts = cases.map(_.kind)
            val body = header ++ aliases.flatMap(a => "" +: literal(CanonicalEmitter.pascal(a.name), texts(a))) ++
              ("" +: literal(s"${CanonicalEmitter.pascal(rule.name)}Kind", kindTexts))
            val source = body.mkString("\n") + classes.mkString + "\n\n\n" +
              union(CanonicalEmitter.pascal(rule.name), kindTexts).mkString("\n") + "\n" +
              "\n" + classesOf(kindTexts).mkString("\n") + "\n" + ClassesDoc
            s"$home.py" -> source
          }
      }
  }

  /** `__init__.py`: every family's module, imported, and listed by the family's schema name in `FAMILIES`. */
  private def index: String = {
    val modules = families.map { case (q, _) => moduleOf(q.name) }.sorted(using Natural)
    val byName = families.map { case (q, _) => q.name }.sorted
    // with no family, nothing is imported from the package and the registry is empty, as ruff writes them
    val imports = if (modules.isEmpty) Vector.empty else ("" +: "from dilf4s.errors import (" +: modules.map(m => s"    $m,")) :+ ")"
    val registry =
      if (byName.isEmpty) Vector("FAMILIES: Final[dict[str, ModuleType]] = {}")
      else ("FAMILIES: Final[dict[str, ModuleType]] = {" +: byName.map(n => s"    ${text(n)}: ${moduleOf(n)},")) :+ "}"
    (Vector(
      s"${Quotes}GENERATED by models-gen from the error families of shared/schemas. Do not edit.",
      "",
      "The error families of the schemas, one module each: a frozen dataclass per kind, the family's `Kind`",
      "literal and the family as the union of its kinds. A refusal names its family by module, as",
      "`canonical.TypeMismatch`.",
      Quotes,
      "",
      "from types import ModuleType",
      "from typing import Final"
    ) ++ imports ++ Vector("") ++ registry ++
    Vector(s"${Quotes}Every family's module, by the family's schema name.$Quotes", "", "__all__ = [") ++
    ("FAMILIES" +: modules).map(m => s"    ${text(m)},") :+ "]").mkString("", "\n", "\n")
  }

  /**
   * The first family whose module has no Python name, or a name Python keeps (a keyword, or a name of the form
   * `__name__`, the package's own), or a name a module or the package refers to, which importing it would rebind; or
   * that shares its module with another family.
   */
  private def moduleProblem: Option[GenError] = {
    val named = families.map { case (q, _) => q -> moduleOf(q.name) }
    named.collectFirst {
      case (q, m) if !Profile.isIdentifier(m) => outside(q, ProfileRefusal.InvalidMemberIdentifier(m))
      case (q, m) if Keywords(m) || (m.length >= 4 && m.startsWith("__") && m.endsWith("__")) || ImportedNames(m) =>
        GenError.ReservedName(q.toString, Language.Python, m)
    }
      .orElse(named.groupBy(_._2).toVector.sortBy(_._1).collectFirst {
        case (m, qs) if qs.size > 1 => GenError.NameClash("Python modules", m, qs.map(_._1.toString))
      })
  }

  /** Every file of `dilf4s.errors`: a module per family and `__init__.py`, by file name. */
  def files: Either[GenError, Vector[(String, String)]] =
    moduleProblem.toLeft(()).flatMap(_ => families.traverse { case (q, cases) => module(q, cases) }).map { ms =>
      (ms :+ ("__init__.py" -> index)).sortBy(_._1)
    }
}

object PythonEmitter {

  /** The column ruff formats the package at. */
  val Width: Int = 120

  /**
   * The module a family is: its name without `-error`, in lowercase snake_case (`merkle-error` is `merkle`), the form
   * ruff requires of a module's name.
   */
  def moduleOf(family: String): String = family.stripSuffix("-error").replace('-', '_').toLowerCase(java.util.Locale.ROOT)

  /** A wire key as the Rust emitter names its field, before any escape (`keyBytes` is `key_bytes`). */
  private def plain(key: String): String = RustEmitter.snakeWords(key).mkString("_")

  /**
   * A wire key's Python attribute: the Rust field's name, so the binding passes Rust's names (`self` is `self_`, as in
   * Rust), and a Python keyword with a trailing `_` (`from_`).
   */
  def attribute(key: String): String = {
    val rust = RustEmitter.fieldName(key).stripPrefix("r#")
    if (Keywords(rust)) s"${rust}_" else rust
  }

  /** Python's keywords (`keyword.kwlist`): no attribute or module may be one. */
  // scalafix:off DisableSyntax.noTry, DisableSyntax.noFinally
  val Keywords: Set[String] = Set(
    "False",
    "None",
    "True",
    "and",
    "as",
    "assert",
    "async",
    "await",
    "break",
    "class",
    "continue",
    "def",
    "del",
    "elif",
    "else",
    "except",
    "finally",
    "for",
    "from",
    "global",
    "if",
    "import",
    "in",
    "is",
    "lambda",
    "nonlocal",
    "not",
    "or",
    "pass",
    "raise",
    "return",
    "try",
    "while",
    "with",
    "yield"
  )
  // scalafix:on DisableSyntax.noTry, DisableSyntax.noFinally

  /** The names a module refers to or declares itself, which no kind, family or alias may be. */
  val ModuleNames: Set[String] = Set("Final", "Literal", "TypeAlias", "Preview", "CLASSES")

  /** The types a field's annotation names, which no attribute may be: its class's annotations would read the attribute. */
  val AnnotationNames: Set[String] = Set("int", "bool", "str", "tuple")

  /** The attributes every class inherits outside the `__name__` form (`type.mro`), which a dataclass reads as a default. */
  val Inherited: Set[String] = Set("mro")

  /**
   * The names a module or the package (`__init__.py`) binds or refers to, which no module may be, since importing it
   * would rebind the name (or, for `kind`, every class's last attribute would hide it from mypy).
   */
  val ImportedNames: Set[String] = ModuleNames ++ AnnotationNames ++
    Set("annotations", "dataclass", "field", Helper.Renamed.name, "final", "kind", "FAMILIES", "ModuleType", "dict")

  /** How a module names `dataclasses.field`: as itself, or by another name when a kind has a field named `field`. */
  enum Helper(val name: String) {
    case Field extends Helper("field")
    case Renamed extends Helper("dataclass_field")
  }

  /**
   * The order ruff sorts imported names and `__all__` in (isort's, and RUF022's within a kind of name): natural, as
   * `strnatcmp` (the `natord` crate) compares, so `a2` comes before `a10`. A run of digits opening with `0` is compared
   * digit by digit from the left (`a0a`, `a00`, `a01`); any other by its length, then its first different digit.
   */
  val Natural: Ordering[String] = {
    def digit(c: Char): Boolean = c >= '0' && c <= '9'
    // a left-aligned run: the first different digit decides, and a run that ends first is the lesser
    @scala.annotation.tailrec
    def left(a: List[Char], b: List[Char]): (Int, List[Char], List[Char]) = (a, b) match {
      case (x :: xs, y :: ys) if digit(x) && digit(y) => if (x == y) left(xs, ys) else (x.compare(y), a, b)
      case (x :: _, _) if digit(x)                    => (1, a, b)
      case (_, y :: _) if digit(y)                    => (-1, a, b)
      case _                                          => (0, a, b)
    }
    // a right-aligned run: the longer run decides, else its first different digit
    @scala.annotation.tailrec
    def right(a: List[Char], b: List[Char], bias: Int): (Int, List[Char], List[Char]) = (a, b) match {
      case (x :: xs, y :: ys) if digit(x) && digit(y) => right(xs, ys, if (bias == 0) x.compare(y) else bias)
      case (x :: _, _) if digit(x)                    => (1, a, b)
      case (_, y :: _) if digit(y)                    => (-1, a, b)
      case _                                          => (bias, a, b)
    }
    @scala.annotation.tailrec
    def compare(a: List[Char], b: List[Char]): Int = (a, b) match {
      case (Nil, Nil) => 0
      case (Nil, _)   => -1
      case (_, Nil)   => 1
      case (x :: _, y :: _) if digit(x) && digit(y) =>
        val (c, restA, restB) = if (x == '0' || y == '0') left(a, b) else right(a, b, 0)
        if (c != 0) c else compare(restA, restB)
      case (x :: xs, y :: ys) => if (x == y) compare(xs, ys) else x.compare(y)
    }
    (a, b) => compare(a.toList, b.toList)
  }

  /** What opens and closes a docstring. */
  private val Quotes: String = "\"\"\""

  /** The documentation of a module's `CLASSES`. */
  private val ClassesDoc: String =
    s"${Quotes}Every kind's class, in the order of the family's kinds: the binding finds a class by its kind's position.$Quotes\n"

  /** Schema comment lines as one paragraph, each whitespace character a space. */
  private def comment(lines: Vector[String]): String =
    lines.map(_.map(c => if (whitespace(c)) ' ' else c).trim).mkString(" ").trim

  /**
   * Whether `c` is whitespace as Python's `str.isspace` and ruff read it. A comment's whitespace is written as a space,
   * since ruff trims any other at a docstring line's ends.
   */
  private def whitespace(c: Char): Boolean = Character.isWhitespace(c) || Character.isSpaceChar(c) || c == '\u0085'

  private def nonEmpty(text: String, fallback: String): String = if (text.isEmpty) fallback else text

  /**
   * A line of a docstring: a backslash doubled, three quotes, which would end it, escaped, and a character Python
   * source cannot hold or ruff refuses in a string written as its escape.
   */
  private def escaped(text: String): String =
    text.flatMap {
      case '\\'                => "\\\\"
      case c if unprintable(c) => f"\\x${c.toInt}%02x"
      case '\u200b'            => "\\u200b"
      case c                   => c.toString
    }
      .replace(Quotes, "\\\"" * 3)

  /** The characters Python source may not hold (NUL) or ruff refuses in a string, written as escapes. */
  private def unprintable(c: Char): Boolean = c < ' ' || c == '\u007f'

  /**
   * A Python string literal, quoted as ruff quotes it: in double quotes, unless the text holds more of them than single
   * quotes; the quote and a backslash escaped, and a control character.
   */
  def text(s: String): String = {
    val quote = if (s.count(_ == '"') > s.count(_ == '\'')) '\'' else '"'
    quote.toString + s.flatMap {
      case c if c == quote     => s"\\$c"
      case '\\'                => "\\\\"
      case '\n'                => "\\n"
      case '\t'                => "\\t"
      case '\r'                => "\\r"
      case c if unprintable(c) => f"\\x${c.toInt}%02x"
      case '\u200b'            => "\\u200b"
      case c                   => c.toString
    } + quote.toString
  }

  /** A text's length as Python counts it: in code points. */
  private def length(s: String): Int = s.codePointCount(0, s.length)

  /** `from module import names`, on one line within the width, else one name per line, as ruff formats it. */
  def imported(module: String, names: Vector[String]): Vector[String] = {
    val line = s"from $module import ${names.mkString(", ")}"
    if (length(line) <= Width) Vector(line) else (s"from $module import (" +: names.map(n => s"    $n,")) :+ ")"
  }

  /** A `Literal` alias, one text per line when it does not fit on one. */
  private def literal(name: String, texts: Vector[String]): Vector[String] = {
    val one = s"$name: TypeAlias = Literal[${texts.map(text).mkString(", ")}]"
    if (length(one) <= Width) Vector(one) else (s"$name: TypeAlias = Literal[" +: texts.map(t => s"    ${text(t)},")) :+ "]"
  }

  /** A union alias, its members on one line, else on a line of their own, else one per line. */
  private def union(name: String, members: Vector[String]): Vector[String] = {
    val one = s"$name: TypeAlias = ${members.mkString(" | ")}"
    val inner = s"    ${members.mkString(" | ")}"
    if (length(one) <= Width) Vector(one)
    else if (length(inner) <= Width) Vector(s"$name: TypeAlias = (", inner, ")")
    else (s"$name: TypeAlias = (" +: members.zipWithIndex.map { case (m, i) => if (i == 0) s"    $m" else s"    | $m" }) :+ ")"
  }

  /** `CLASSES`, every kind's class in the family's order, one per line when it does not fit on one. */
  private def classesOf(kinds: Vector[String]): Vector[String] = {
    val one = s"CLASSES: Final = (${kinds.mkString(", ")}${if (kinds.size == 1) "," else ""})"
    if (length(one) <= Width) Vector(one) else ("CLASSES: Final = (" +: kinds.map(k => s"    $k,")) :+ ")"
  }

  /** A docstring at `indent`, wrapped, with a Google-style list of `attributes` (name and documentation). */
  private def docstring(summary: String, indent: String, attributes: Vector[(String, String)]): Vector[String] = {
    // a docstring opening with a quote escapes it: ruff would put a space before it, which its own lint refuses (D210)
    val opened = (first: String) => if (first.startsWith("\"")) s"\\$first" else first
    val width = Width - length(indent)
    // the prose is wrapped as written, then each line escaped, so no escape is split across lines
    val wrapped = wrap(nonEmpty(summary, "No description."), width - 3)
    // the summary ends as a sentence
    val lines = (wrapped.dropRight(1) ++ wrapped.lastOption.map(l => if (Vector(".", ":", ")").exists(l.endsWith)) l else s"$l."))
      .map(escaped)
    val all =
      if (attributes.isEmpty) lines
      else
        lines ++ Vector("", "Attributes:") ++ attributes.flatMap {
          case (name, doc) => wrap(s"$name: ${nonEmpty(doc, "See the schema.")}", width - 4, "    ").map(w => s"    ${escaped(w)}")
        }
    all match {
      // one line of prose is a one-line docstring, however long, as ruff writes it
      case Vector(only)  => Vector(s"$indent$Quotes${opened(only)}$Quotes")
      case first +: rest => (s"$indent$Quotes${opened(first)}" +: rest.map(l => if (l.isEmpty) "" else s"$indent$l")) :+ s"$indent$Quotes"
      case _             => Vector(s"$indent$Quotes$Quotes")
    }
  }

  // Python's textwrap (CPython 3.13 and 3.14), with its defaults: tabs expanded, whitespace as spaces, a long word
  // broken (after a hyphen when it can be), whitespace dropped at a line's ends, and words broken after hyphens. Unlike
  // 3.12, a line that is full when a long word comes drops its trailing whitespace

  /** textwrap's whitespace: what separates words, and what it replaces with a space. */
  private val Whitespace: String = "\t\n\u000b\u000c\r "

  /** textwrap's `wordsep_re`: a run of whitespace, an em-dash between words, or a word, possibly hyphenated. */
  private val WordSeparator = {
    val ws = "[\\t\\n\\x0b\\x0c\\r ]"
    val nws = "[^\\t\\n\\x0b\\x0c\\r ]"
    val wp = "[\\w!\"'&.,?]"
    val lt = "[^\\d\\W]"
    s"(?U)($ws+|(?<=$wp)-{2,}(?=\\w)|$nws+?(?:-(?:(?<=$lt{2}-)|(?<=$lt-$lt-))(?=$lt-?$lt)|(?=$ws|\\z)|(?<=$wp)(?=-{2,}\\w)))".r
  }

  /** Whether a chunk is all whitespace, as Python's `str.strip` reads it. */
  private def blank(s: String): Boolean = s.forall(whitespace)

  /** textwrap's chunks of `text`: its tabs expanded, its whitespace made spaces, split by [[WordSeparator]]. */
  private def chunks(text: String): List[String] = {
    // a tab advances to the next multiple of 8 code points, as `str.expandtabs` counts
    val points = text.codePoints.toArray.toVector
      .foldLeft((Vector.empty[Int], 0)) {
        case ((out, column), c) if c == '\t'.toInt               => (out ++ Vector.fill(8 - column % 8)(' '.toInt), column + 8 - column % 8)
        case ((out, _), c) if c == '\n'.toInt || c == '\r'.toInt => (out :+ c, 0)
        case ((out, column), c)                                  => (out :+ c, column + 1)
      }
      ._1
      .map(c => if (c < 0x80 && Whitespace.contains(c.toChar)) ' '.toInt else c)
    val expanded = new String(points.toArray, 0, points.size)
    val (end, pieces) = WordSeparator.findAllMatchIn(expanded).foldLeft((0, Vector.empty[String])) {
      case ((from, acc), m) => (m.end, acc :+ expanded.substring(from, m.start) :+ m.group(1))
    }
    (pieces :+ expanded.substring(end)).filter(_.nonEmpty).toList
  }

  /** The first `n` code points of `s`, and the rest. */
  private def splitAt(s: String, n: Int): (String, String) = {
    val at = s.offsetByCodePoints(0, n.min(length(s)))
    (s.substring(0, at), s.substring(at))
  }

  /**
   * textwrap's `_handle_long_word`: as much of the chunk `long` as fits in `spaceLeft`, broken after its last hyphen
   * there when non-hyphens come before it, and the rest.
   */
  private def broken(long: String, spaceLeft: Int): (String, String) = {
    val points = long.codePoints.toArray.toVector
    val hyphen = points.take(spaceLeft).lastIndexOf('-'.toInt)
    val end = if (points.size > spaceLeft && hyphen > 0 && points.take(hyphen).exists(_ != '-'.toInt)) hyphen + 1 else spaceLeft
    splitAt(long, end)
  }

  /** Python's `textwrap.wrap(text, width, subsequent_indent=indent)`. */
  def wrap(text: String, width: Int, indent: String = ""): Vector[String] = {
    @scala.annotation.tailrec
    def lines(rest: List[String], done: Vector[String]): Vector[String] = rest match {
      case Nil => done
      case _ =>
        val prefix = if (done.isEmpty) "" else indent
        val room = width - length(prefix)
        val start = rest match {
          case first :: more if blank(first) && done.nonEmpty => more
          case all                                            => all
        }
        @scala.annotation.tailrec
        def fill(todo: List[String], line: Vector[String], used: Int): (Vector[String], List[String]) = todo match {
          case next :: more if used + length(next) <= room => fill(more, line :+ next, used + length(next))
          case _                                           => (line, todo)
        }
        val (filled, left) = fill(start, Vector.empty, 0)
        val (line, remaining) = left match {
          // a full line takes nothing of the long word (3.13 on)
          case long :: more if length(long) > room && (room < 1 || room > filled.map(length).sum) =>
            val (head, tail) = broken(long, if (room < 1) 1 else room - filled.map(length).sum)
            (filled :+ head, tail :: more)
          case _ => (filled, left)
        }
        val kept = line.lastOption.filter(blank).fold(line)(_ => line.dropRight(1))
        lines(remaining, if (kept.isEmpty) done else done :+ (prefix + kept.mkString))
    }
    lines(chunks(text), Vector.empty)
  }
}
