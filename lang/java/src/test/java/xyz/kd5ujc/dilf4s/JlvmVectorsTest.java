package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static xyz.kd5ujc.dilf4s.V.*;

import java.io.IOException;
import java.util.Arrays;
import java.util.Comparator;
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
import xyz.kd5ujc.dilf4s.error.ZkError;

/**
 * {@code shared/vectors/jlvm_v1.json} through the Java API: every case evaluated by {@link Jlvm#evaluate} on the
 * loaded backends, its outcome (the value's CBOR and JSON surface, or the refusal whole), gas and warnings exactly as
 * the vector has them; and every alias and decoding row, a refused one's error whole. The binding's BN254 engine is
 * gnark, whose own refusal ({@code Backend}) no row holds (conformance.md section 6): its one row is accounted for by
 * name, with gnark's exact refusal.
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
    assertEquals(15, rows.size());
    assertEquals(13L, rows.stream().filter(r -> map(get(r, "outcome")).get("error").isPresent()).count(), "the refused forms");
    assertAll(rows.stream().map(r -> () -> {
      final Value form = built(get(r, "form"));
      final Value.Map outcome = map(get(r, "outcome"));
      final Result<Jlvm.Program, JlvmError> read = Jlvm.fromCanonical(form);
      if (outcome.get("error").isPresent()) {
        assertEquals(ErrorWire.row(outcome, "error"), ErrorWire.jlvmWhole(err(read, str(r, "name"))), str(r, "name"));
      } else {
        assertEquals(str(outcome, "cbor"), hex(ok(Jlvm.encode(ok(read, str(r, "name"))), "encode")), str(r, "name"));
      }
    }));
  }

  /**
   * One case as the reference's harness runs it: the program, the data, then the bindings in code-point order of their
   * names, each read only once those before it are (a refusal there is the outcome, using no gas); the built bindings
   * built; then the evaluation at the case's gas limit.
   */
  static Jlvm.Outcome run(Value.Map c) {
    final Result<Read, JlvmError> read = Jlvm.parse(str(c, "program"))
      .flatMap(program -> Jlvm.parseValue(str(c, "data")).flatMap(data -> bindings(c).map(env -> new Read(program, data, env))));
    return read.fold(e -> new Jlvm.Outcome(0L, Result.<Value, JlvmError>err(e), List.of()), r -> {
      final Map<String, Value> bindings = new LinkedHashMap<>();
      r.env().forEach(b -> bindings.put(b.getKey(), b.getValue()));
      opt(c, "built").ifPresent(b -> map(b).entries().forEach((k, recipe) -> bindings.put(k, built(recipe))));
      final long limit = opt(c, "gasLimit").map(l -> big(l).longValueExact()).orElse(Jlvm.DEFAULT_GAS_LIMIT);
      return ok(Jlvm.evaluate(V.backends(), r.program(), r.data(), bindings, limit), str(c, "name"));
    });
  }

  /** A case's texts, read. */
  private record Read(Jlvm.Program program, Value data, List<Map.Entry<String, Value>> env) {}

  /** Code-point order on text ({@code String}'s own order is UTF-16's, which differs past U+FFFF). */
  private static final Comparator<String> CODE_POINT_ORDER = (a, b) -> Arrays.compare(a.codePoints().toArray(), b.codePoints().toArray());

  /** A case's bindings, read in code-point order of their names ({@code jlvm-vectors.cddl} {@code env}), none after a refusal. */
  private static Result<List<Map.Entry<String, Value>>, JlvmError> bindings(Value.Map c) {
    return opt(c, "env").stream()
      .flatMap(e -> map(e).entries().entrySet().stream())
      .sorted(Map.Entry.comparingByKey(CODE_POINT_ORDER))
      .reduce(
        Result.<List<Map.Entry<String, Value>>, JlvmError>ok(List.of()),
        (read, x) -> read.flatMap(done -> Jlvm.parseValue(text(x.getValue())).map(v -> Stream.concat(done.stream(), Stream.of(Map.entry(x.getKey(), v))).toList())),
        (a, b) -> a
      );
  }

  /**
   * The rows gnark, the binding's BN254 engine, refuses with its own reason, by name: the row records the pure engines'
   * refusal ({@code NotOnCurve} of G1), gnark its {@code Backend} status for the pairing's 192 input bytes.
   */
  private static final Map<String, JlvmError> GNARK = Map.of(
    "metakit zk_opcode vector 289",
    new JlvmError.Crypto(
      JlvmError.Op.BN254_PAIRING,
      new JlvmError.CryptoReason.Refused(
        new JlvmError.Role.Pairing(),
        new CryptoCause.Zk(new ZkError.InvalidPoint(new ZkError.PointReason.Backend(ZkError.Operation.PAIRING, 4, 192L)))
      )
    )
  );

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
    assertEquals(3484, rows.size(), "the cases");
    assertEquals(
      GNARK.keySet(),
      rows.stream().map(c -> str(c, "name")).filter(GNARK::containsKey).collect(Collectors.toSet()),
      "gnark's own refusals name rows"
    );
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
          final Optional<JlvmError> gnark = Optional.ofNullable(GNARK.get(name));
          assertEquals(
            gnark.map(ErrorWire::jlvmWhole).map(Object.class::cast).or(() -> opt(expected, "error").map(ErrorWire::plain)),
            Optional.of(ErrorWire.jlvmWhole(e.error())),
            name + ": the refusal, whole"
          );
          // the row holds the pure engines' refusal, not gnark's
          gnark.ifPresent(g -> assertNotEquals(ErrorWire.row(expected, "error"), ErrorWire.jlvmWhole(g), name + ": the row's refusal"));
        }
      }
    }));
  }

  @Test
  void outcomesCover() {
    final List<Value.Map> rows = rows(vectors, "cases");
    final long values = rows.stream().filter(c -> map(get(c, "outcome")).get("cbor").isPresent()).count();
    final long causes = rows.stream()
      .filter(c -> map(get(c, "outcome")).get("error").map(e -> map(e).get("cause").isPresent()).orElse(false))
      .count();
    final long built = rows.stream().filter(c -> c.get("built").isPresent()).count();
    assertAll(
      () -> assertEquals(1159L, values, "the cases with a value"),
      () -> assertEquals(111L, causes, "the cases with a Crypto cause"),
      () -> assertEquals(27L, built, "the cases with built bindings"),
      () -> assertTrue(rows.stream().filter(c -> c.get("built").isPresent()).flatMap(c -> map(get(c, "built")).entries().values().stream().map(V::built))
        .anyMatch(v -> v.weight() > (1L << 20)), "a built binding is far heavier than its description")
    );
  }
}
