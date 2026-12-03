package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static xyz.kd5ujc.dilf4s.V.*;

import java.io.IOException;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.CanonicalError;
import xyz.kd5ujc.dilf4s.error.CryptoCause;
import xyz.kd5ujc.dilf4s.error.JlvmError;
import xyz.kd5ujc.dilf4s.error.NotJson;
import xyz.kd5ujc.dilf4s.error.Preview;
import xyz.kd5ujc.dilf4s.error.RenderError;

/**
 * {@code shared/vectors/jlvm_v1.json} through the Java API: every case evaluated by {@link Jlvm#evaluate} on the
 * loaded backends, its outcome (the value's CBOR and JSON surface, or the refusal's kind, op and cause), gas and
 * warnings exactly as the vector has them; and every alias and decoding row.
 */
public class JlvmVectorsTest {

  private static Value.Map vectors;

  @BeforeAll
  static void load() throws IOException {
    vectors = file("jlvm_v1.json");
  }

  @Test
  void aliases() {
    final List<Value.Map> rows = rows(vectors, "aliases");
    assertEquals(4, rows.size());
    assertAll(rows.stream().map(r -> () -> {
      final Jlvm.Program alias = ok(Jlvm.parse(str(r, "program")), str(r, "alias"));
      final Jlvm.Program own = ok(Jlvm.parse(str(r, "own")), str(r, "op"));
      assertEquals(own, alias, str(r, "alias") + " parses as " + str(r, "op"));
      assertEquals(str(r, "cbor"), hex(ok(Jlvm.encode(alias), "encode")), str(r, "alias") + ": its canonical CBOR");
      assertEquals(str(r, "id"), ok(Jlvm.id(alias), "id").hex(), str(r, "alias") + ": its id");
      assertEquals(alias, ok(Jlvm.decode(hexAt(r, "cbor")), "decode"), str(r, "alias") + ": its CBOR reads back");
      assertEquals(alias, ok(Jlvm.fromCanonical(ok(Jlvm.toCanonical(alias), "canonical")), "fromCanonical"), "its canonical form reads back");
    }));
  }

  @Test
  void decodings() {
    final List<Value.Map> rows = rows(vectors, "decodings");
    assertEquals(6, rows.size());
    assertAll(rows.stream().map(r -> () -> {
      final Value form = built(get(r, "form"));
      final Value.Map outcome = map(get(r, "outcome"));
      final Result<Jlvm.Program, JlvmError> read = Jlvm.fromCanonical(form);
      if (outcome.get("error").isPresent()) {
        assertEquals(kind(JLVM_KINDS, str(outcome, "error")), err(read, str(r, "name")).kind(), str(r, "name"));
      } else {
        assertEquals(str(outcome, "cbor"), hex(ok(Jlvm.encode(ok(read, str(r, "name"))), "encode")), str(r, "name"));
      }
    }));
  }

  /**
   * One case as the reference's harness runs it: the program, the data and the bindings read in that order (a refusal
   * there is the outcome, using no gas), the built bindings built, then the evaluation at the case's gas limit.
   */
  static Jlvm.Outcome run(Value.Map c) {
    final Result<Jlvm.Program, JlvmError> program = Jlvm.parse(str(c, "program"));
    final Result<Value, JlvmError> data = Jlvm.parseValue(str(c, "data"));
    final Map<String, Result<Value, JlvmError>> env = opt(c, "env").map(e -> map(e).entries().entrySet().stream()
      .collect(Collectors.toMap(Map.Entry::getKey, x -> Jlvm.parseValue(text(x.getValue())), (a, b) -> a, LinkedHashMap<String, Result<Value, JlvmError>>::new)))
      .orElse(new LinkedHashMap<>());
    final Optional<JlvmError> early = Stream.concat(Stream.of(program.failure(), data.failure()), env.values().stream().map(Result::failure))
      .flatMap(Optional::stream)
      .findFirst();
    return early.map(e -> new Jlvm.Outcome(0L, Result.<Value, JlvmError>err(e), List.of())).orElseGet(() -> {
      final Map<String, Value> bindings = new LinkedHashMap<>();
      env.forEach((k, v) -> bindings.put(k, ok(v, k)));
      opt(c, "built").ifPresent(b -> map(b).entries().forEach((k, recipe) -> bindings.put(k, built(recipe))));
      final long limit = opt(c, "gasLimit").map(l -> big(l).longValueExact()).orElse(Jlvm.DEFAULT_GAS_LIMIT);
      return ok(Jlvm.evaluate(V.backends(), ok(program, "program"), ok(data, "data"), bindings, limit), str(c, "name"));
    });
  }

  private static Optional<JlvmError.Site> op(JlvmError e) {
    return switch (e) {
      case JlvmError.Type t -> Optional.of(t.op());
      case JlvmError.Arity a -> Optional.of(a.op());
      case JlvmError.Arithmetic a -> Optional.of(a.op());
      case JlvmError.Domain d -> Optional.of(d.op());
      case JlvmError.Crypto c -> Optional.of(c.op());
      case JlvmError.Malformed m -> Optional.empty();
      case JlvmError.Limit l -> Optional.empty();
      case JlvmError.OutOfGas o -> Optional.empty();
      case JlvmError.TypeMismatch t -> Optional.empty();
    };
  }

  /** A Crypto error's cause, typed: its family and that family's kind. */
  private static Optional<Labels.Cause> cause(JlvmError e) {
    return e instanceof JlvmError.Crypto c ? c.cause().map(JlvmVectorsTest::cause) : Optional.empty();
  }

  private static Labels.Cause cause(CryptoCause c) {
    return switch (c) {
      case CryptoCause.Signing s -> new Labels.Cause(Labels.CauseFamily.SIGNING, s.error().kind());
      case CryptoCause.Sigma s -> new Labels.Cause(Labels.CauseFamily.SIGMA, s.error().kind());
      case CryptoCause.Zk z -> new Labels.Cause(Labels.CauseFamily.ZK, z.error().kind());
      case CryptoCause.Groth16 g -> new Labels.Cause(Labels.CauseFamily.GROTH16, g.error().kind());
      case CryptoCause.Vrf v -> new Labels.Cause(Labels.CauseFamily.VRF, v.error().kind());
      case CryptoCause.Hash h -> new Labels.Cause(Labels.CauseFamily.HASH, h.error().kind());
      case CryptoCause.Merkle m -> new Labels.Cause(Labels.CauseFamily.MERKLE, m.error().kind());
      case CryptoCause.Trie t -> new Labels.Cause(Labels.CauseFamily.TRIE, t.error().kind());
      case CryptoCause.Poseidon p -> new Labels.Cause(Labels.CauseFamily.POSEIDON, p.error().kind());
      case CryptoCause.PoseidonMerkle p ->
        new Labels.Cause(Labels.CauseFamily.POSEIDON_MERKLE, p.error().kind());
    };
  }

  /** The cause a vector records, {@code {family: kind}}, typed. */
  private static Labels.Cause expectedCause(Value x) {
    final Map<String, Value> entries = map(x).entries();
    assertEquals(1, entries.size(), "a cause names one family");
    final Map.Entry<String, Value> only = entries.entrySet().iterator().next();
    final Labels.CauseFamily family = label(Labels.CauseFamily.values(), only.getKey());
    return new Labels.Cause(family, family.kind(text(only.getValue())));
  }

  /** Why the JSON surface does not show a value: the binding's exact typed {@code Malformed} refusal. */
  private enum SurfaceOmission {
    NON_TERMINATING_RATIONAL,
    OVER_LONG_NUMBER,
    HEX_TEXT;

    JlvmError refusal() {
      return new JlvmError.Malformed(switch (this) {
        case NON_TERMINATING_RATIONAL -> notJson(NotJson.NON_TERMINATING_RATIONAL);
        case OVER_LONG_NUMBER -> notJson(NotJson.OVER_LONG_NUMBER);
        case HEX_TEXT -> new JlvmError.MalformedReason.HexTextSurface();
      });
    }

    private static JlvmError.MalformedReason notJson(NotJson what) {
      return new JlvmError.MalformedReason.Render(new RenderError.Canonical(new CanonicalError.NotJsonRepresentable(what)));
    }
  }

  /** The values the JSON surface does not show, by case, each with its reason. */
  private static final Map<String, SurfaceOmission> OMITTED = Map.of(
    "metakit JsonLogicSpec: division handles repeating decimals without exception", SurfaceOmission.NON_TERMINATING_RATIONAL,
    "dilf4s hex: 1 × bytes", SurfaceOmission.HEX_TEXT,
    "dilf4s +: two 700-bit rationals", SurfaceOmission.NON_TERMINATING_RATIONAL,
    "dilf4s *: two 700-bit rationals", SurfaceOmission.NON_TERMINATING_RATIONAL,
    "dilf4s /: two 700-bit rationals", SurfaceOmission.NON_TERMINATING_RATIONAL,
    "dilf4s %: two 700-bit rationals", SurfaceOmission.NON_TERMINATING_RATIONAL,
    "dilf4s min: two 700-bit rationals", SurfaceOmission.NON_TERMINATING_RATIONAL,
    "dilf4s max: two 700-bit rationals", SurfaceOmission.NON_TERMINATING_RATIONAL,
    "dilf4s abs: a 700-bit rational", SurfaceOmission.NON_TERMINATING_RATIONAL
  );

  @Test
  void cases() {
    final List<Value.Map> rows = rows(vectors, "cases");
    assertEquals(3435, rows.size(), "the cases");
    assertEquals(
      OMITTED.keySet(),
      rows.stream()
        .filter(c -> map(get(c, "outcome")).get("cbor").isPresent() && map(get(c, "outcome")).get("json").isEmpty())
        .map(c -> str(c, "name"))
        .collect(Collectors.toSet()),
      "the values the JSON surface does not show"
    );
    assertAll(rows.stream().map(c -> () -> {
      final String name = str(c, "name");
      final Jlvm.Outcome o = run(c);
      final Value.Map expected = map(get(c, "outcome"));
      assertEquals(num(c, "gasUsed"), o.gasUsed(), name + ": the gas used");
      final List<Jlvm.Warning> warnings = arr(get(c, "warnings")).items().stream().map(v -> {
        final Value.Map warning = map(v);
        final Value.Map path = map(get(warning, "path"));
        return switch (label(Labels.WarningKind.values(), str(warning, "kind"))) {
          case AMBIGUOUS_PATH -> (Jlvm.Warning) new Jlvm.Warning.AmbiguousPath(new Preview(str(path, "head"), num(path, "length"), bool(path, "truncated")));
        };
      }).toList();
      assertEquals(warnings, o.warnings(), name + ": the warnings in order");
      switch (o.result()) {
        case Result.Ok<Value, JlvmError> v -> {
          assertEquals(opt(expected, "cbor").map(V::text), Optional.of(hex(ok(Cbor.encode(v.value()), "encode"))), name + ": the value's CBOR");
          // a value without "json" is one the surface does not show, refused for its case's exact reason
          assertEquals(
            opt(expected, "json").<Result<String, JlvmError>>map(x -> Result.ok(text(x))).orElseGet(() -> Result.err(OMITTED.get(name).refusal())),
            Jlvm.renderValue(v.value()),
            name + ": the value's JSON surface"
          );
        }
        case Result.Err<Value, JlvmError> e -> {
          assertEquals(
            opt(expected, "error").map(x -> kind(JLVM_KINDS, text(x))),
            Optional.of(e.error().kind()),
            name + ": the refusal"
          );
          assertEquals(opt(expected, "op").map(x -> Labels.site(text(x))), op(e.error()), name + ": the refusal's op");
          assertEquals(opt(expected, "cause").map(JlvmVectorsTest::expectedCause), cause(e.error()), name + ": the refusal's cause");
        }
      }
    }));
  }

  @Test
  void outcomesCover() {
    final List<Value.Map> rows = rows(vectors, "cases");
    final long values = rows.stream().filter(c -> map(get(c, "outcome")).get("cbor").isPresent()).count();
    final long causes = rows.stream().filter(c -> map(get(c, "outcome")).get("cause").isPresent()).count();
    final long built = rows.stream().filter(c -> c.get("built").isPresent()).count();
    assertAll(
      () -> assertEquals(1156L, values, "the cases with a value"),
      () -> assertEquals(106L, causes, "the cases with a Crypto cause"),
      () -> assertEquals(21L, built, "the cases with built bindings"),
      () -> assertTrue(rows.stream().filter(c -> c.get("built").isPresent()).flatMap(c -> map(get(c, "built")).entries().values().stream().map(V::built))
        .anyMatch(v -> v.weight() > (1L << 20)), "a built binding is far heavier than its description")
    );
  }
}
