package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static xyz.kd5ujc.dilf4s.V.*;

import java.math.BigInteger;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import org.junit.jupiter.api.Test;
import xyz.kd5ujc.dilf4s.error.JlvmError;
import xyz.kd5ujc.dilf4s.error.Preview;

/**
 * The host bindings are read as given and never merged (jlvm.md section 4.1): before an evaluation compiles or runs,
 * with no gas used, a limit outside the range is {@code Limit}, then a name given twice is {@code DuplicateBinding},
 * then a name that is not text is {@code BindingName}, the first such name in code-point order; through both entry
 * points.
 */
public class JlvmHostBindingsTest {

  private static final Value DATA = ok(Jlvm.parseValue("null"), "data");
  private static final Jlvm.Program READ_A = ok(Jlvm.parse("{\"var\": \"$a\"}"), "a program");
  // compiles to Malformed(BindingName("a.b")): a let name with '.'
  private static final Jlvm.Program UNCOMPILABLE = ok(Jlvm.parse("{\"let\": [[[\"a.b\", 1]], 1]}"), "a program");
  private static final JlvmError DUPLICATE = new JlvmError.Malformed(new JlvmError.MalformedReason.DuplicateBinding());

  private static Value integer(long n) {
    return ok(Value.integer(BigInteger.valueOf(n)), "an integer");
  }

  private static JlvmError notText(Preview name) {
    return new JlvmError.Malformed(new JlvmError.MalformedReason.BindingName(name));
  }

  /** The program, then the same program compiled first when it compiles. */
  private static List<Jlvm.Outcome> both(Jlvm.Program p, Map<String, ? extends Value> env, long limit) {
    final Jlvm.Outcome direct = ok(Jlvm.evaluate(backends(), p, DATA, env, limit), "evaluate");
    return Jlvm.compile(p).failure().isPresent()
      ? List.of(direct)
      : List.of(direct, ok(Jlvm.evaluate(backends(), ok(Jlvm.compile(p), "compile"), DATA, env, limit), "evaluate compiled"));
  }

  private static void refused(String what, JlvmError expected, List<Jlvm.Outcome> outcomes) {
    for (final Jlvm.Outcome o : outcomes) {
      assertAll(
        () -> assertEquals(Optional.of(expected), o.result().failure(), what + ": the refusal"),
        () -> assertEquals(0L, o.gasUsed(), what + ": no gas used"),
        () -> assertEquals(List.of(), o.warnings(), what + ": no warnings")
      );
    }
  }

  @Test
  void aNameGivenTwiceIsDuplicateBindingNeverMerged() {
    final Map<String, Value> twice = new IdentityHashMap<>();
    twice.put(String.valueOf(new char[] {'a'}), integer(1));
    twice.put(String.valueOf(new char[] {'a'}), integer(2));
    final Map<String, Value> withNotText = new IdentityHashMap<>(twice);
    withNotText.put("\ud800", Value.nul());
    assertEquals(2, twice.size(), "two keys");
    refused("a name twice", DUPLICATE, both(READ_A, twice, Jlvm.DEFAULT_GAS_LIMIT));
    refused("before the program is compiled", DUPLICATE, both(UNCOMPILABLE, twice, Jlvm.DEFAULT_GAS_LIMIT));
    refused("before a name that is not text", DUPLICATE, both(READ_A, withNotText, Jlvm.DEFAULT_GAS_LIMIT));
    for (final Jlvm.Outcome o : both(READ_A, twice, -1L)) {
      assertEquals(JlvmError.Limit.class, o.result().failure().orElseThrow().getClass(), "the limit first");
    }
  }

  @Test
  void aNameThatIsNotTextIsBindingNameTheFirstInCodePointOrder() {
    // U+FF00 orders before U+1F600 by code point, after it by UTF-16 code unit (0xD83D)
    final String bmp = "＀\ud800";
    final String astral = "😀\ud800";
    final Preview bmpPreview = new Preview("＀�", 6, false);
    final Map<String, Value> two = new LinkedHashMap<>();
    two.put("a", integer(1));
    two.put(astral, Value.nul());
    two.put(bmp, Value.nul());
    final Map<String, Value> reversed = new LinkedHashMap<>();
    reversed.put(bmp, Value.nul());
    reversed.put(astral, Value.nul());
    reversed.put("a", integer(1));
    final Map<String, Value> three = new LinkedHashMap<>(two);
    three.put("\udc00", Value.nul());
    assertAll(
      () -> refused("one name", notText(new Preview("�", 3, false)), both(READ_A, Map.of("\ud800", Value.nul()), Jlvm.DEFAULT_GAS_LIMIT)),
      () -> refused("of two", notText(bmpPreview), both(READ_A, two, Jlvm.DEFAULT_GAS_LIMIT)),
      () -> refused("in any map order", notText(bmpPreview), both(READ_A, reversed, Jlvm.DEFAULT_GAS_LIMIT)),
      () -> refused("of three", notText(new Preview("�", 3, false)), both(READ_A, three, Jlvm.DEFAULT_GAS_LIMIT)),
      () -> refused("before compiling", notText(bmpPreview), both(UNCOMPILABLE, two, Jlvm.DEFAULT_GAS_LIMIT)),
      () -> {
        for (final Jlvm.Outcome o : both(READ_A, two, Jlvm.MAX_GAS_LIMIT + 1)) {
          assertEquals(JlvmError.Limit.class, o.result().failure().orElseThrow().getClass(), "the limit first");
        }
      }
    );
  }

  @Test
  void namesGivenOnceEvaluateAndAProgramThatDoesNotCompileIsRefusedAfterThem() {
    final Jlvm.Outcome o = ok(Jlvm.evaluate(backends(), READ_A, DATA, Map.of("a", integer(7), "b", Value.nul()), Jlvm.DEFAULT_GAS_LIMIT), "evaluate");
    assertEquals("7", ok(Jlvm.renderValue(ok(o.result(), "the value")), "its rendering"), "the binding read");
    refused(
      "a let name with '.'",
      notText(new Preview("a.b", 3, false)),
      List.of(ok(Jlvm.evaluate(backends(), UNCOMPILABLE, DATA, Map.of("a", integer(7)), Jlvm.DEFAULT_GAS_LIMIT), "evaluate"))
    );
  }
}
