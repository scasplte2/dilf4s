package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.fail;

import java.util.LinkedHashMap;
import java.util.Map;

import xyz.kd5ujc.dilf4s.error.CanonicalError;
import xyz.kd5ujc.dilf4s.error.EncodeError;
import xyz.kd5ujc.dilf4s.error.NumberBound;
import xyz.kd5ujc.dilf4s.error.Preview;
import xyz.kd5ujc.dilf4s.error.RenderError;
import xyz.kd5ujc.dilf4s.error.SchemaReason;
import xyz.kd5ujc.dilf4s.error.UnsupportedItem;

/**
 * A Java error as its family's canonical value ({@code shared/schemas/codec-errors.cddl}): a map of its {@code "kind"}
 * and that kind's fields, an absent optional field left out, as a vector row holds the whole error. The tests compare
 * it to a row's error whole. Java's {@link SchemaReason.NullArgument} has no wire form (its host case is the schema's
 * position-based one), so no row can hold it.
 */
final class ErrorWire {
  private ErrorWire() {}

  private static final class Fields {
    private final Map<String, Value> fields = new LinkedHashMap<>();

    Fields(String kind) {
      fields.put("kind", text(kind));
    }

    Fields put(String key, Value v) {
      fields.put(key, v);
      return this;
    }

    Fields put(String key, long n) {
      return put(key, Value.integer(n));
    }

    Fields optional(String key, java.util.OptionalLong n) {
      n.ifPresent(x -> put(key, x));
      return this;
    }

    Value.Map value() {
      return V.ok(Value.map(fields), "a family's map");
    }
  }

  private static Value text(String s) {
    return V.ok(Value.text(s), "a family's text");
  }

  static Value preview(Preview p) {
    return V.ok(Value.map(Map.of("head", text(p.head()), "length", Value.integer(p.length()))), "a preview");
  }

  static Value canonical(CanonicalError e) {
    return switch (e) {
      case CanonicalError.UnpairedSurrogate x -> new Fields("UnpairedSurrogate").value();
      case CanonicalError.DuplicateKey x -> new Fields("DuplicateKey").put("key", preview(x.key())).value();
      case CanonicalError.RationalTooWide x -> new Fields("RationalTooWide").put("limit", x.limit()).value();
      case CanonicalError.IntegerTooWide x -> new Fields("IntegerTooWide").put("limit", x.limit()).value();
      case CanonicalError.JsonSyntax x -> new Fields("JsonSyntax").put("offset", x.offset()).put("reason", text(x.reason().wire())).value();
      case CanonicalError.InvalidNumber x -> {
        final Fields f = new Fields("InvalidNumber").optional("length", x.length()).optional("offset", x.offset());
        x.bound().ifPresent(b -> f.put("bound", numberBound(b)));
        yield f.value();
      }
      case CanonicalError.NotJsonRepresentable x -> new Fields("NotJsonRepresentable").put("what", text(x.what().wire())).value();
      case CanonicalError.TypeMismatch x -> new Fields("TypeMismatch").put("reason", schemaReason(x.reason())).value();
      case CanonicalError.UnexpectedEnd x -> new Fields("UnexpectedEnd").put("offset", x.offset()).value();
      case CanonicalError.TrailingBytes x -> new Fields("TrailingBytes").put("offset", x.offset()).value();
      case CanonicalError.DepthExceeded x -> new Fields("DepthExceeded").put("limit", x.limit()).value();
      case CanonicalError.NonCanonical x -> new Fields("NonCanonical").put("offset", x.offset()).put("reason", text(x.reason().wire())).value();
      case CanonicalError.Unsupported x -> new Fields("Unsupported").put("offset", x.offset()).put("item", unsupportedItem(x.item())).value();
      case CanonicalError.InvalidUtf8 x -> new Fields("InvalidUtf8").put("offset", x.offset()).value();
    };
  }

  static Value numberBound(NumberBound b) {
    return switch (b) {
      case NumberBound.Digits d -> new Fields("Digits").put("digits", d.digits()).put("limit", d.limit()).value();
      case NumberBound.Scale s -> new Fields("Scale").put("scale", s.scale()).put("limit", s.limit()).value();
      case NumberBound.Exponents x -> new Fields("Exponents").put("exponents", x.exponents()).put("limit", x.limit()).value();
    };
  }

  static Value unsupportedItem(UnsupportedItem i) {
    return switch (i) {
      case UnsupportedItem.FloatOrSimple x -> new Fields("FloatOrSimple").put("info", x.info()).value();
      case UnsupportedItem.SimpleValue x -> new Fields("SimpleValue").put("value", x.value()).value();
      case UnsupportedItem.IndefiniteLength x -> new Fields("IndefiniteLength").value();
      case UnsupportedItem.ReservedInfo x -> new Fields("ReservedInfo").put("info", x.info()).value();
      case UnsupportedItem.Tag x -> new Fields("Tag").put("tag", V.ok(Value.integer(x.tag()), "a tag")).value();
      case UnsupportedItem.NonTextKey x -> new Fields("NonTextKey").value();
    };
  }

  /** A schema reason's canonical value; {@link SchemaReason.NullArgument} has none, so a test meeting one fails. */
  static Value schemaReason(SchemaReason r) {
    return switch (r) {
      case SchemaReason.ScaleBound x -> new Fields("ScaleBound").put("actual", x.actual()).put("maximum", x.maximum()).value();
      case SchemaReason.JsonDecoderRefusal x -> fail("no vector holds a JSON decoder's refusal: " + x);
      case SchemaReason.IntegerRange x -> {
        final Fields f = new Fields("IntegerRange").put("bits", x.bits());
        x.lower().ifPresent(b -> f.put("lower", integerBound(b)));
        x.upper().ifPresent(b -> f.put("upper", integerBound(b)));
        yield f.value();
      }
      case SchemaReason.ByteLength x -> new Fields("ByteLength").put("actual", x.actual()).put("lower", x.lower()).optional("upper", x.upper()).value();
      case SchemaReason.TextLength x -> new Fields("TextLength").put("actual", x.actual()).put("lower", x.lower()).optional("upper", x.upper()).value();
      case SchemaReason.ArrayLength x -> new Fields("ArrayLength").put("actual", x.actual()).put("lower", x.lower()).optional("upper", x.upper()).value();
      case SchemaReason.PatternMismatch x -> new Fields("PatternMismatch").put("pattern", text(x.pattern().wire())).put("actual", preview(x.actual())).value();
      case SchemaReason.NullArgument x -> fail("a null argument has no wire form: " + x);
    };
  }

  static Value integerBound(SchemaReason.IntegerBound b) {
    return switch (b) {
      case SchemaReason.IntegerBound.Exact x -> new Fields("Exact").put("value", V.ok(Value.integer(x.value()), "an end")).value();
      case SchemaReason.IntegerBound.Wide x -> new Fields("Wide").put("negative", Value.bool(x.negative())).put("bits", x.bits()).value();
    };
  }

  static Value encode(EncodeError e) {
    return switch (e) {
      case EncodeError.TooLarge x -> new Fields("TooLarge").put("limit", x.limit()).value();
      case EncodeError.TypeMismatch x -> new Fields("TypeMismatch").put("reason", schemaReason(x.reason())).value();
    };
  }

  static Value render(RenderError e) {
    return switch (e) {
      case RenderError.Canonical x -> new Fields("Canonical").put("cause", canonical(x.error())).value();
      case RenderError.TooLarge x -> new Fields("TooLarge").put("limit", x.limit()).value();
    };
  }
}
