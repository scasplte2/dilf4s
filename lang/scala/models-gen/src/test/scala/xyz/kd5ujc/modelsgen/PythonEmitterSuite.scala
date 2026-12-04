package xyz.kd5ujc.modelsgen

import cats.syntax.all._

import xyz.kd5ujc.test.fixtureAt

import weaver.FunSuite

/**
 * The Python emitter: the shapes the binding and the package rely on (a module per family, `CLASSES` in the kinds'
 * order, Rust's field names, a closed type's `Literal` in the first family's module), the names it refuses, and
 * Python's `textwrap`, which wraps its prose. `SdkSourcesSuite` compares the committed modules.
 */
object PythonEmitterSuite extends FunSuite {

  /** The Python files of `modules` (name and CDDL), as `SdkSources.generate` emits them, by file name. */
  private def emit(modules: (String, String)*): Either[GenError, Map[String, String]] =
    modules.toVector.traverse { case (m, cddl) => CddlParser.parse(cddl).leftMap(GenError.Parse(m, _)).map(m -> Vector(_)) }.flatMap {
      parsed =>
        val profile = new Profile(Schema.build(parsed))
        val names = parsed.map(_._1)
        names
          .flatTraverse(profile.module)
          .flatMap(rules => new PythonEmitter(rules.toMap, profile.schema.doc, names.flatMap(profile.schema.declared)).files)
          .map(_.toMap)
    }

  /** Module `file` of one schema module `x-errors` holding `cddl`. */
  private def module(cddl: String, file: String = "x.py"): Either[GenError, String] =
    emit("x-errors" -> cddl).flatMap(_.get(file).toRight(GenError.UnknownModule(file, "the Python files")))

  private def holds(out: Either[GenError, String], line: String, what: String) =
    expect(out.exists(_.contains(line)), out.map(identity).fixtureAt(what))

  private val kinds = "x-error-kind = \"A\" / \"B\"\n"

  /** A family `x-error` whose kind `A` holds `fields`, beside its kind rule and `rest`. */
  private def family(fields: String, rest: String = ""): String = s"x-error = { \"kind\": \"A\", $fields // \"kind\": \"B\" }\n$kinds$rest"

  private def python(rule: String, reason: ProfileRefusal): Either[GenError, Nothing] =
    Left(GenError.Unsupported(rule, UnsupportedFeature.OutsideProfile(ProfileRefusal.ForLanguage(Language.Python, reason))))

  test("a bounded array is a tuple of its element, from its own module or another's, at any depth; an unbounded one is refused") {
    val b = "seg-kind = \"Key\" / \"Index\"\nseg = { \"kind\": \"Key\", \"n\": uint // \"kind\": \"Index\", \"i\": uint }\n"
    val a = ";# import b-errors as b\n" + family(
      "\"segments\": [0*16 b.seg], \"kinds\": [1*8 value-kind], \"small\": [0*2 uint .le 7], \"nested\": [0*2 [0*3 uint]]",
      "value-kind = \"null\" / \"bool\"\n"
    )
    val out = emit("a-errors" -> a, "b-errors" -> b).flatMap(_.get("x.py").toRight(GenError.UnknownModule("x.py", "the Python files")))
    def unbounded(array: String) =
      expect.same(
        Left(GenError.Unsupported("x-errors:x-error", UnsupportedFeature.OutsideProfile(ProfileRefusal.UnboundedErrorArray))),
        module(family(s"\"n\": $array")).map(_ => ())
      )
    holds(out, "    segments: tuple[seg.Seg, ...]\n", "another module's family")
      .and(holds(out, "\nfrom dilf4s.errors import seg\n", "imported"))
      .and(holds(out, "    kinds: tuple[ValueKind, ...]\n", "a closed type of this module"))
      .and(holds(out, "\nValueKind: TypeAlias = Literal[\"null\", \"bool\"]\n", "its Literal"))
      .and(holds(out, "    small: tuple[int, ...]\n", "an element written with a control"))
      .and(holds(out, "    nested: tuple[tuple[int, ...], ...]\n", "an array of arrays"))
      .and(Vector("[* uint]", "[1* uint]", "[+ uint]", "[0*2 [* uint]]", "[0*2 [+ uint]]").foldMap(unbounded))
  }

  test("a family of one kind is a module; a kind-led record without its kind rule is none; CLASSES lists the kinds in order") {
    val x = ";# import hash-errors as hash\n" +
      "x-warning = { \"kind\": \"Only\", \"n\": uint .le 9, \"m\": 129..hash.max-safe-integer }\nx-warning-kind = \"Only\"\n" +
      "x-record = { \"kind\": \"Plain\", \"n\": uint }\n" +
      "x-error = { \"kind\": \"A\" // \"kind\": \"B\" }\n" + kinds
    val out = emit("x-errors" -> x, "hash-errors" -> "max-safe-integer = 9007199254740991\n")
    val one = out.map(_.getOrElse("x_warning.py", ""))
    val several = out.map(_.getOrElse("x.py", ""))
    expect
      .same(Right(Set("x_warning.py", "x.py", "__init__.py")), out.map(_.keySet))
      .and(holds(one, "\nXWarningKind: TypeAlias = Literal[\"Only\"]\n", "its kinds, a closed choice of one"))
      .and(holds(one, "\nclass Only:\n", "its one class"))
      .and(holds(one, "\nXWarning: TypeAlias = Only\n", "the family, its one class"))
      .and(holds(one, "\nCLASSES: Final = (Only,)\n", "its classes, a tuple of one"))
      .and(holds(one, "    m: int\n", "a range whose end names another schema's constant is an integer"))
      .and(holds(several, "\nCLASSES: Final = (A, B)\n", "every kind's class, in the family's order"))
      .and(
        holds(
          several,
          "\nclass A:\n    \"\"\"No description.\"\"\"\n\n    kind: Literal[\"A\"] = field(default=\"A\", init=False)\n",
          "a kind"
        )
      )
      .and(
        holds(
          several,
          "\"\"\"GENERATED by models-gen from shared/schemas/x-errors.cddl (`x-error`). Do not edit.\n\nAn error family.\n\"\"\"",
          "its header"
        )
      )
  }

  test("the package lists every family's module, imported, and FAMILIES by the family's schema name") {
    val cddl = "b-error = { \"kind\": \"A\" // \"kind\": \"B\" }\nb-error-kind = \"A\" / \"B\"\n" +
      "a-b = { \"kind\": \"C\" // \"kind\": \"D\" }\na-b-kind = \"C\" / \"D\"\n"
    val init = emit("x-errors" -> cddl).map(_.getOrElse("__init__.py", ""))
    holds(init, "from dilf4s.errors import (\n    a_b,\n    b,\n)\n", "the modules, by name")
      .and(holds(init, "FAMILIES: Final[dict[str, ModuleType]] = {\n    \"a-b\": a_b,\n    \"b-error\": b,\n}\n", "by family"))
      .and(holds(init, "__all__ = [\n    \"FAMILIES\",\n    \"a_b\",\n    \"b\",\n]\n", "__all__"))
  }

  test("a field's annotation: an integer of any width, a boolean, a pattern, a preview, an optional field, another family") {
    val preview = "preview = { \"head\": text, \"length\": uint .le 9007199254740991 }\n"
    val inner = "y-error = { \"kind\": \"C\" // \"kind\": \"D\" }\ny-error-kind = \"C\" / \"D\"\n"
    val out = module(
      family(
        "\"wide\": int, \"neg\": nint, \"flag\": bool, \"hex\": text .regexp \"([0-9a-f]{2})*\", \"p\": preview, ? \"count\": uint, \"why\": y-error",
        preview + inner
      )
    )
    holds(
      out,
      "    wide: int\n    neg: int\n    flag: bool\n    hex: str\n    p: Preview\n    count: int | None\n    why: y.YError\n",
      "fields"
    )
      .and(holds(out, "\nfrom dilf4s._preview import Preview\nfrom dilf4s.errors import y\n", "the preview, then the modules, imported"))
  }

  test("a closed type is declared in the module of the first family, in schema order, that names it; others name its module") {
    val cddl = "b-error = { \"kind\": \"B1\", \"s\": scheme // \"kind\": \"B2\" }\nb-error-kind = \"B1\" / \"B2\"\n" +
      "a-error = { \"kind\": \"A1\", \"s\": scheme // \"kind\": \"A2\" }\na-error-kind = \"A1\" / \"A2\"\nscheme = \"x\" / \"y\"\n"
    val out = emit("x-errors" -> cddl)
    val a = out.map(_.getOrElse("a.py", ""))
    val b = out.map(_.getOrElse("b.py", ""))
    holds(b, "\nScheme: TypeAlias = Literal[\"x\", \"y\"]\n", "in b, written first")
      .and(holds(b, "    s: Scheme\n", "named there"))
      .and(holds(a, "    s: b.Scheme\n", "named by its module elsewhere"))
      .and(holds(a, "\nfrom dilf4s.errors import b\n", "which is imported"))
      .and(expect(a.exists(!_.contains("Scheme: TypeAlias")), "declared once"))
  }

  test("a choice naming a choice of texts lists its own texts, then the named choice's, as Rust's ALL does") {
    val out = module(family("\"site\": site", "site = op / \"var\"\nop = \"if\" / \"and\"\n"))
    holds(out, "\nSite: TypeAlias = Literal[\"var\", \"if\", \"and\"]\n", "the texts, then the named choice's")
      .and(holds(out, "    site: Site\n", "the field"))
  }

  test("a kind rule of named texts lists the kinds; an escaped kind is its text") {
    val named = "x-error = { \"kind\": \"A\" // \"kind\": \"B\" }\nx-error-kind = x-a / x-b\nx-a = \"A\"\nx-b = \"B\"\n"
    val escaped = "x-error = { \"kind\": \"\\A\" // \"kind\": \"B\" }\nx-error-kind = \"\\A\" / \"B\"\n"
    holds(module(named), "\nCLASSES: Final = (A, B)\n", "named texts, in the kind rule's order (Rust's index())")
      .and(holds(module(named), "\nXErrorKind: TypeAlias = Literal[\"A\", \"B\"]\n", "the kinds"))
      .and(holds(module(escaped), "\nCLASSES: Final = (A, B)\n", "an escaped kind, in its schema order"))
  }

  test("a choice of texts behind an alias and an array, and an enumeration by its labels, a field written over lines") {
    val flags = module(family("\"flags\": flag-list", "flag-list = [0*2 flag]\nflag = \"on\" / \"off\"\n"))
    val modes = module(
      "x-error = {\n  \"kind\": \"A\", \"modes\": ; the modes, on the next line\n    [\n    0*2 mode\n  ] //\n  \"kind\": \"B\"\n}\n" + kinds +
      "mode = &(left: -1, right: 0x2, up: 0b11, down: -0x4, back: -0b101,)\n"
    )
    holds(flags, "\nFlag: TypeAlias = Literal[\"on\", \"off\"]\n", "the choice behind the alias and the array")
      .and(holds(flags, "    flags: tuple[Flag, ...]\n", "the field, a tuple of the choice"))
      .and(holds(modes, "\nMode: TypeAlias = Literal[\"left\", \"right\", \"up\", \"down\", \"back\"]\n", "the profile's integer syntax"))
      .and(holds(modes, "    modes: tuple[Mode, ...]\n", "read over lines"))
  }

  test("a field is named as Rust names it, a Python keyword escaped and documented by its wire key; a field named field") {
    val from = module(family("\n  ; The start.\n  \"from\": uint"))
    val field = module(family("\"field\": uint"))
    expect
      .same(
        Vector("from_", "class_", "key_bytes", "from_key", "self_", "x25519_public_key"),
        Vector("from", "class", "keyBytes", "fromKey", "self", "x25519PublicKey").map(PythonEmitter.attribute)
      )
      .and(holds(from, "    from_: int\n", "the attribute, escaped"))
      .and(holds(from, "        from_: The start (wire key `from`).\n", "its docstring keeps the wire key"))
      .and(
        holds(field, "\nfrom dataclasses import dataclass\nfrom dataclasses import field as dataclass_field\n", "imported by another name")
      )
      .and(holds(field, "    field: int\n    kind: Literal[\"A\"] = dataclass_field(default=\"A\", init=False)\n", "the kind's default"))
  }

  test("an import past the width is one name per line") {
    val names = Vector.tabulate(12)(i => s"module_$i")
    expect
      .same(Vector("from dilf4s.errors import module_0, module_1"), PythonEmitter.imported("dilf4s.errors", names.take(2)))
      .and(
        expect.same(("from dilf4s.errors import (" +: names.map(n => s"    $n,")) :+ ")", PythonEmitter.imported("dilf4s.errors", names))
      )
  }

  test("a name the module declares twice, refers to or declares itself is refused") {
    val reserved = (name: String) => Left(GenError.ReservedName("x-errors:x-error", Language.Python, name))
    expect
      .same(
        Left(GenError.NameClash("x-errors:x-error", "Misuse", Vector("misuse", "\"Misuse\""))),
        module(
          "x-error = { \"kind\": \"Misuse\", \"misuse\": misuse // \"kind\": \"Other\" }\nx-error-kind = \"Misuse\" / \"Other\"\nmisuse = \"a\" / \"b\"\n"
        )
      )
      .and(
        expect.same(
          Left(GenError.NameClash("x-errors:x-error", "XError", Vector("x-error", "\"XError\""))),
          module("x-error = { \"kind\": \"XError\" // \"kind\": \"B\" }\nx-error-kind = \"XError\" / \"B\"\n")
        )
      )
      .and(
        expect
          .same(reserved("CLASSES"), module("x-error = { \"kind\": \"CLASSES\" // \"kind\": \"B\" }\nx-error-kind = \"CLASSES\" / \"B\"\n"))
      )
      .and(
        expect
          .same(reserved("Literal"), module("x-error = { \"kind\": \"Literal\" // \"kind\": \"B\" }\nx-error-kind = \"Literal\" / \"B\"\n"))
      )
      .and(expect.same(reserved("kind"), module(family("\"Kind\": uint"))))
  }

  test("a family whose module has no Python name, is a keyword, or is another family's, in lowercase, is refused") {
    val pair = (name: String, k: String) => s"$name = { \"kind\": \"${k}1\" // \"kind\": \"${k}2\" }\n$name-kind = \"${k}1\" / \"${k}2\"\n"
    expect
      .same(Left(GenError.ReservedName("x-errors:class-error", Language.Python, "class")), module(pair("class-error", "C")))
      .and(
        expect
          .same(Left(GenError.ReservedName("x-errors:__init__-error", Language.Python, "__init__")), module(pair("__init__-error", "C")))
      )
      .and(
        expect.same(
          Left(GenError.NameClash("Python modules", "x", Vector("x-errors:x-error", "x-errors:x"))),
          module(pair("x-error", "A") + pair("x", "C"))
        )
      )
      .and(
        expect.same(
          Left(GenError.NameClash("Python modules", "zeta", Vector("x-errors:Zeta-error", "x-errors:zeta"))),
          module(pair("Zeta-error", "A") + pair("zeta", "C"))
        )
      )
      .and(expect.same(Right(Set("zeta.py", "__init__.py")), emit("x-errors" -> pair("Zeta-error", "C")).map(_.keySet)))
  }

  test("given a model the profile would refuse, the emitter refuses it, typed, for Python") {
    val rule = QName("t", "e")
    val record = QName("t", "r")
    val cycle = QName("t", "c")
    def refused(t: FieldType) = {
      val models = Map(
        rule   -> ModelRule.ErrorFamily(QName("t", "e-kind"), Vector(ErrorCase("A", "A", Vector(ProfileField("n", false, t))))),
        record -> ModelRule.Record(Vector(ProfileField("x", false, FieldType.Uint))),
        cycle  -> ModelRule.Alias(FieldType.Ref(cycle))
      )
      new PythonEmitter(models).files
    }
    Vector(
      FieldType.Text                            -> ProfileRefusal.FreeTextInError("A", "n"),
      FieldType.SizedText(0, 8)                 -> ProfileRefusal.FreeTextInError("A", "n"),
      FieldType.Vec(FieldType.Text, 0, Some(2)) -> ProfileRefusal.FreeTextInError("A", "n"),
      FieldType.Bytes                           -> ProfileRefusal.ErrorField(FieldType.Bytes),
      FieldType.AnyValue                        -> ProfileRefusal.ErrorField(FieldType.AnyValue),
      FieldType.LitText("x")                    -> ProfileRefusal.ErrorField(FieldType.LitText("x")),
      FieldType.Vec(FieldType.Uint, 0, None)    -> ProfileRefusal.UnboundedErrorArray,
      FieldType.Ref(record)                     -> ProfileRefusal.ErrorField(FieldType.Ref(record)),
      FieldType.Ref(cycle)                      -> ProfileRefusal.AliasCycle(cycle)
    ).foldMap { case (t, reason) => expect.same(python("t:e", reason), refused(t)) }
      .and(expect.same(Left(GenError.UnresolvedName("t", "gone")), refused(FieldType.Ref(QName("t", "gone")))))
  }

  test("prose wraps as Python's textwrap wraps it: at whitespace and after hyphens, a long word broken") {
    // each expectation is CPython's `textwrap.wrap(text, width, subsequent_indent=indent)`
    Vector(
      ("the SP1 statement commits only the kind, the op and the cause (zk-jlvm.md).", 40, "") ->
      Vector("the SP1 statement commits only the kind,", "the op and the cause (zk-jlvm.md)."),
      ("Hello there -- you goof-ball, use the -b option!", 10, "") -> Vector(
        "Hello",
        "there --",
        "you goof-",
        "ball, use",
        "the -b",
        "option!"
      ),
      ("a version-key-hex-of-forty-characters-and-more here", 12, "    ") ->
      Vector("a version-", "    key-hex-", "    of-", "    forty-ch", "    aracters", "    -and-", "    more", "    here"),
      ("x ----------------- y", 8, "")        -> Vector("x ------", "--------", "--- y"),
      ("tab\tseparated  and  spaced", 12, "") -> Vector("tab", "separated", "and  spaced"),
      ("aaaaaaaaaaaaaaaaaaaaaaaaa", 10, "")   -> Vector("aaaaaaaaaa", "aaaaaaaaaa", "aaaaa"),
      // a tab after a character outside the BMP: one code point, so seven spaces
      ("\uD83D\uDE00\tQ", 120, "") -> Vector("\uD83D\uDE00       Q"),
      // a line full when a long word comes keeps nothing of it and drops its trailing space (3.13 on; 3.12 keeps it)
      ("abcd efghijklmnop", 5, "")         -> Vector("abcd", "efghi", "jklmn", "op"),
      ("ab cd efghijklmnopqr st", 6, "  ") -> Vector("ab cd", "  efgh", "  ijkl", "  mnop", "  qr", "  st")
    ).foldMap { case ((text, width, indent), lines) => expect.same(lines, PythonEmitter.wrap(text, width, indent)) }
  }

  test("prose is wrapped as written, then escaped line by line: no escape is split, and NUL is written as its escape") {
    val doc = (kind: String) => s"x-error = {\n  ; $kind\n  \"kind\": \"A\" // \"kind\": \"B\"\n}\n$kinds"
    val long = "x" * 112
    holds(module(doc(long + "\\y")), s"    \"\"\"$long\\\\\n    y.\n    \"\"\"\n", "the backslash, doubled on its own line")
      .and(
        holds(
          module("; the \u0000family\u001b\u200b, \"\"\"quoted\"\"\"\n" + doc("a\u007fb")),
          "\nthe \\x00family\\x1b\\u200b, \\\"\\\"\\\"quoted\\\"\\\"\\\"\n\"\"\"\n",
          "the family's"
        )
      )
      .and(holds(module(doc("a\u007fb")), "    \"\"\"a\\x7fb.\"\"\"\n", "a kind's"))
  }

  test("a docstring is written as ruff keeps it: one line of prose on one line, a leading quote escaped, whitespace a space") {
    val doc = (kind: String) => s"x-error = {\n  ; $kind\n  \"kind\": \"A\" // \"kind\": \"B\"\n}\n$kinds"
    val slashes = "\\" * 100
    holds(module(doc(slashes + "y")), s"    \"\"\"${slashes * 2}y.\"\"\"\n", "past the width once escaped, still one line")
      .and(holds(module(doc("\"quoted\" first")), "    \"\"\"\\\"quoted\" first.\"\"\"\n", "a quote first, escaped"))
      .and(holds(module(doc("\u00a0a\u00a0b\u2003c\u3000")), "    \"\"\"a b c.\"\"\"\n", "whitespace, trimmed at the ends"))
  }

  test("a schema's file name is escaped in the header, and a package of no family imports none and lists none") {
    val name = "x\"\"\"y-errors"
    val header = emit(name -> family("\"n\": uint")).flatMap(_.get("x.py").toRight(GenError.UnknownModule("x.py", "the Python files")))
    val none = emit("x-errors" -> "r = { \"n\": uint }\n")
    holds(header, "\"\"\"GENERATED by models-gen from shared/schemas/x\\\"\\\"\\\"y-errors.cddl (`x-error`). Do not edit.\n", "the header")
      .and(expect.same(Right(Set("__init__.py")), none.map(_.keySet)))
      .and(
        holds(
          none.map(_.getOrElse("__init__.py", "")),
          "\"\"\"\n\nfrom types import ModuleType\nfrom typing import Final\n\nFAMILIES: Final[dict[str, ModuleType]] = {}\n\"\"\"Every",
          "an empty registry"
        )
      )
  }

  test("imported modules and __all__ are in ruff's natural order: a run of digits by its value") {
    val pair = (name: String, k: String) => s"$name = { \"kind\": \"${k}1\" // \"kind\": \"${k}2\" }\n$name-kind = \"${k}1\" / \"${k}2\"\n"
    val out = emit("x-errors" -> (family("\"p\": a10-error, \"q\": a2-error") + pair("a10-error", "C") + pair("a2-error", "D")))
    expect
      .same(
        // the pinned ruff's I001 and RUF022 order of these names
        Vector(
          "a0",
          "a0_1",
          "a0a",
          "a00",
          "a00b",
          "a001",
          "a01",
          "a09",
          "a1",
          "a1_0",
          "a1b2",
          "a1b10",
          "a2",
          "a10",
          "a10b",
          "a_b",
          "ab",
          "b",
          "x9y",
          "x10y",
          "z"
        ),
        Vector(
          "a10",
          "ab",
          "a_b",
          "a1",
          "a2",
          "a01",
          "a00",
          "a0a",
          "a001",
          "a0",
          "a00b",
          "b",
          "a1b2",
          "a1b10",
          "x9y",
          "x10y",
          "a0_1",
          "a09",
          "a1_0",
          "a10b",
          "z"
        )
          .sorted(using PythonEmitter.Natural)
      )
      .and(holds(out.map(_.getOrElse("x.py", "")), "\nfrom dilf4s.errors import a2, a10\n", "a module's import"))
      .and(holds(out.map(_.getOrElse("__init__.py", "")), "from dilf4s.errors import (\n    a2,\n    a10,\n    x,\n)\n", "the package's"))
      .and(
        holds(
          out.map(_.getOrElse("__init__.py", "")),
          "__all__ = [\n    \"FAMILIES\",\n    \"a2\",\n    \"a10\",\n    \"x\",\n]\n",
          "__all__"
        )
      )
  }

  test("a text is double-quoted unless it holds more double quotes than single ones, as ruff quotes it") {
    expect
      .same(
        Vector("\"ab\"", "'a\"b'", "\"a\\\"b'c\"", "'a\"\"b\\'c'", "\"a'b\"", "\"a\\\\b\\n\\x01\""),
        Vector("ab", "a\"b", "a\"b'c", "a\"\"b'c", "a'b", "a\\b\n\u0001").map(PythonEmitter.text)
      )
      .and(
        holds(module(family("\"site\": site", "site = \"a\\\"b\" / \"c\"\n")), "\nSite: TypeAlias = Literal['a\"b', \"c\"]\n", "a Literal")
      )
  }

  test("a kind field past the width puts its call's arguments on a line of their own; a line that cannot fit is refused") {
    val long = "K" + "a" * 39
    val longer = "K" + "a" * 99
    def kinds(k: String) = s"x-error = { \"kind\": \"$k\", \"n\": uint // \"kind\": \"B\" }\nx-error-kind = \"$k\" / \"B\"\n"
    val nested = (1 to 12).foldLeft("uint")((t, _) => s"[0*2 $t]")
    def wide(name: String, columns: Int) = python("x-errors:x-error", ProfileRefusal.LineWidth(name, columns, PythonEmitter.Width))
    holds(
      module(kinds(long)),
      s"""    kind: Literal["$long"] = field(\n        default="$long", init=False\n    )\n""",
      "the arguments, a line of their own"
    ).and(expect.same(wide(longer, "    kind: Literal[\"".length + 100 + "\"] = field(".length), module(kinds(longer))))
      .and(
        expect
          .same(wide("n", "    n: ".length + 12 * "tuple[".length + "int".length + 12 * ", ...]".length), module(family(s"\"n\": $nested")))
      )
  }

  test("a name Python keeps, or one a module refers to, is no kind, alias, module or attribute") {
    val pair = (name: String, k: String) => s"$name = { \"kind\": \"${k}1\" // \"kind\": \"${k}2\" }\n$name-kind = \"${k}1\" / \"${k}2\"\n"
    val reserved = (rule: String, name: String) => Left(GenError.ReservedName(s"x-errors:$rule", Language.Python, name))
    val y = "y-error = { \"kind\": \"C\" // \"kind\": \"D\" }\ny-error-kind = \"C\" / \"D\"\n"
    expect
      .same(
        reserved("x-error", "False"),
        module("x-error = { \"kind\": \"False\" // \"kind\": \"B\" }\nx-error-kind = \"False\" / \"B\"\n")
      )
      .and(expect.same(reserved("x-error", "None"), module(family("\"n\": none", "none = \"a\" / \"b\"\n"))))
      .and(Vector("__debug__", "__path__", "field", "int", "final", "dict", "annotations", "kind").foldMap { m =>
        expect.same(reserved(s"$m-error", m), module(pair(s"$m-error", "C")))
      })
      // a module's name is lowercase, as ruff requires: `Final` is the decorator's `final`, `FAMILIES` is no clash
      .and(expect.same(reserved("Final-error", "final"), module(pair("Final-error", "C"))))
      .and(expect.same(Right(Set("families.py", "__init__.py")), emit("x-errors" -> pair("FAMILIES-error", "C")).map(_.keySet)))
      .and(Vector("int", "bool", "str", "tuple").foldMap(a => expect.same(reserved("x-error", a), module(family(s"\"$a\": uint")))))
      .and(expect.same(reserved("x-error", "y"), module(family("\"why\": y-error, \"y\": uint", y))))
      .and(expect.same(reserved("x-error", "dataclass_field"), module(family("\"field\": uint, \"dataclassField\": uint"))))
      .and(expect.same(python("x-errors:x-error", ProfileRefusal.InheritedMember("mro")), module(family("\"mro\": uint, \"n\": uint"))))
      .and(
        holds(module(family("\"dataclassField\": uint")), "    dataclass_field: int\n", "harmless while the module imports field as itself")
      )
  }
}
