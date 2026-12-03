package xyz.kd5ujc.dilf4s;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.function.Function;

import xyz.kd5ujc.dilf4s.error.Groth16Error;
import xyz.kd5ujc.dilf4s.error.KesError;
import xyz.kd5ujc.dilf4s.error.SigmaError;
import xyz.kd5ujc.dilf4s.error.VrfError;
import xyz.kd5ujc.dilf4s.error.ZkError;

/**
 * The binding's typed refusals as the shared vectors write them (conformance.md section 2): a map of the kind and each
 * field under its schema key, a nested reason the same way, an absent optional field left out. A vector row read
 * through {@link #plain} compares with it whole, so every field of a pinned refusal is checked.
 */
final class ErrorWire {
  private ErrorWire() {}

  /** A vector's JSON value as plain Java: maps, lists, texts, booleans and longs. */
  static Object plain(Value v) {
    return switch (v) {
      case Value.Map m -> {
        final Map<String, Object> out = new TreeMap<>();
        m.entries().forEach((k, x) -> out.put(k, plain(x)));
        yield out;
      }
      case Value.Array a -> a.items().stream().map(ErrorWire::plain).toList();
      case Value.Text t -> t.value();
      case Value.Int i -> i.value().longValueExact();
      case Value.Bool b -> b.value();
      case Value.Null n -> throw new AssertionError("a refusal holds no null");
      case Value.Rational r -> throw new AssertionError("a refusal holds no rational: " + r);
      case Value.Bytes b -> throw new AssertionError("a refusal holds no bytes");
    };
  }

  /** A call's outcome as a row writes it: {@code success}, or {@code {"error": <the refusal>}}. */
  static <T, E> Object outcome(Result<T, E> r, Object success, Function<E, Map<String, Object>> wire) {
    return switch (r) {
      case Result.Ok<T, E> o -> success;
      case Result.Err<T, E> e -> Map.of("error", wire.apply(e.error()));
    };
  }

  /** A refusal's kind and fields, in the schema's order. */
  private static Map<String, Object> kind(String kind, Object... fields) {
    final Map<String, Object> out = new LinkedHashMap<>();
    out.put("kind", kind);
    for (int i = 0; i < fields.length; i += 2) {
      out.put((String) fields[i], fields[i + 1]);
    }
    return out;
  }

  static Map<String, Object> vrf(VrfError e) {
    return switch (e) {
      case VrfError.Malformed m -> kind("Malformed", "subject", m.subject().wire(), "expected", m.expected(), "actual", m.actual());
      case VrfError.InvalidPublicKey x -> kind("InvalidPublicKey");
      case VrfError.SmallOrderPublicKey x -> kind("SmallOrderPublicKey");
      case VrfError.InvalidGamma x -> kind("InvalidGamma");
      case VrfError.NonCanonicalScalar x -> kind("NonCanonicalScalar");
      case VrfError.ChallengeMismatch x -> kind("ChallengeMismatch");
      case VrfError.KeyMismatch x -> kind("KeyMismatch");
      case VrfError.HashToCurveFailed h -> kind("HashToCurveFailed", "reason", switch (h.reason()) {
        case VrfError.HashToCurveReason.CountersExhausted c -> "countersExhausted";
        case VrfError.HashToCurveReason.Elligator2NoPoint n -> "elligator2NoPoint";
        case VrfError.HashToCurveReason.PointDecode d -> "pointDecode";
      });
      case VrfError.TypeMismatch t -> kind("TypeMismatch");
    };
  }

  private static String kesSubject(KesError.Subject s) {
    return switch (s) {
      case SEED -> "seed";
      case SIGNING_KEY -> "signingKey";
      case VERIFYING_KEY -> "verifyingKey";
      case SIGNATURE -> "signature";
    };
  }

  private static String kesTree(KesError.TreeRole t) {
    return switch (t) {
      case SUM -> "sum";
      case SUPER -> "super";
      case SUB -> "sub";
    };
  }

  static Map<String, Object> kes(KesError e) {
    return switch (e) {
      case KesError.Malformed m -> kind("Malformed", "reason", switch (m.reason()) {
        case KesError.MalformedReason.Width w ->
          kind("Width", "subject", kesSubject(w.subject()), "expected", w.expected(), "actual", w.actual());
        case KesError.MalformedReason.Depth d -> kind("Depth", "actual", (long) d.actual(), "max", (long) d.max());
        case KesError.MalformedReason.Height h -> kind("Height", "actual", (long) h.actual(), "max", (long) h.max());
        case KesError.MalformedReason.Heights h ->
          kind("Heights", "superHeight", (long) h.superHeight(), "subHeight", (long) h.subHeight(), "max", (long) h.max());
        case KesError.MalformedReason.HashOutput h -> kind("HashOutput", "outputSize", h.outputSize(), "minimum", h.minimum());
      });
      case KesError.PeriodOutOfRange p -> kind("PeriodOutOfRange", "period", p.period(), "first", p.first(), "total", p.total());
      case KesError.Exhausted x -> kind("Exhausted", "period", x.period());
      case KesError.InconsistentKey i -> kind("InconsistentKey", "reason", switch (i.reason()) {
        case KesError.Inconsistency.RightSeed r -> kind("RightSeed", "height", (long) r.height());
        case KesError.Inconsistency.RightSeedState r -> kind("RightSeedState", "period", r.period(), "height", (long) r.height());
        case KesError.Inconsistency.ActiveSubtree a -> kind("ActiveSubtree", "height", (long) a.height());
        case KesError.Inconsistency.LeafKey l -> kind("LeafKey");
        case KesError.Inconsistency.LeafNotErased l -> kind("LeafNotErased", "tree", kesTree(l.tree()));
        case KesError.Inconsistency.ErasedLeaf l -> kind("ErasedLeaf", "tree", kesTree(l.tree()));
        case KesError.Inconsistency.UncertifiedSubtree u -> kind("UncertifiedSubtree");
      });
      case KesError.TypeMismatch t -> kind("TypeMismatch");
    };
  }

  static Map<String, Object> sigma(SigmaError e) {
    return switch (e) {
      case SigmaError.InvalidProposition p -> kind("InvalidProposition", "reason", switch (p.reason()) {
        case SigmaError.PropositionReason.Identity i -> kind("Identity", "role", i.role().wire());
        case SigmaError.PropositionReason.Depth d -> kind("Depth", "max", d.max());
        case SigmaError.PropositionReason.Leaves l -> kind("Leaves", "max", l.max());
        case SigmaError.PropositionReason.Threshold t -> kind("Threshold", "k", t.k(), "children", t.children());
        case SigmaError.PropositionReason.EmptyChildren c -> kind("EmptyChildren");
        case SigmaError.PropositionReason.Children c -> kind("Children", "max", c.max());
        case SigmaError.PropositionReason.Weight w -> kind("Weight", "max", w.max());
        case SigmaError.PropositionReason.PointBytes b -> b.actual()
          .map(a -> kind("PointBytes", "role", b.role().wire(), "actual", a.wire()))
          .orElseGet(() -> kind("PointBytes", "role", b.role().wire()));
        case SigmaError.PropositionReason.ChildrenArray c -> kind("ChildrenArray");
        case SigmaError.PropositionReason.ThresholdInteger t -> kind("ThresholdInteger");
        case SigmaError.PropositionReason.UnknownType u -> kind("UnknownType");
        case SigmaError.PropositionReason.ExpectedObject o -> kind("ExpectedObject");
        case SigmaError.PropositionReason.Fields f -> kind("Fields", "proposition", f.proposition().wire(), "count", f.count());
      });
      case SigmaError.InvalidPoint p -> kind("InvalidPoint", "role", p.role().wire(), "reason", switch (p.reason()) {
        case SigmaError.GroupDecodeReason.Width w -> kind("Width", "expected", w.expected(), "actual", w.actual());
        case SigmaError.GroupDecodeReason.InvalidPrefix x -> kind("InvalidPrefix", "actual", (long) x.actual());
        case SigmaError.GroupDecodeReason.CoordinateRange c -> kind("CoordinateRange");
        case SigmaError.GroupDecodeReason.NotOnCurve n -> kind("NotOnCurve");
        case SigmaError.GroupDecodeReason.ForeignPoint f -> kind("NotOnCurve");
        case SigmaError.GroupDecodeReason.NonCanonicalEncoding n -> kind("NonCanonicalEncoding");
      });
      case SigmaError.ProofLength l -> kind("ProofLength", "expected", l.expected(), "actual", l.actual());
      case SigmaError.ResponseOutOfRange r -> kind("ResponseOutOfRange");
      case SigmaError.TypeMismatch t -> kind("TypeMismatch");
    };
  }

  private static Map<String, Object> zkMalformed(ZkError.MalformedReason r) {
    return switch (r) {
      case ZkError.MalformedReason.Width w -> kind("Width", "encoding", w.encoding().wire(), "expected", w.expected(), "actual", w.actual());
      case ZkError.MalformedReason.PairingInputWidth p -> kind("PairingInputWidth", "actual", p.actual());
      case ZkError.MalformedReason.NonCanonical n -> kind("NonCanonical", "coordinate", n.coordinate().wire());
      case ZkError.MalformedReason.Backend b ->
        kind("Backend", "operation", b.operation().wire(), "status", (long) b.status(), "inputWidth", b.inputWidth());
      case ZkError.MalformedReason.BackendFailure f -> kind("BackendFailure", "operation", f.operation().wire(), "inputWidth", f.inputWidth());
    };
  }

  private static Map<String, Object> zkPoint(ZkError.PointReason r) {
    return switch (r) {
      case ZkError.PointReason.NotOnCurve n -> kind("NotOnCurve", "group", n.group().wire());
      case ZkError.PointReason.NotInSubgroup n -> kind("NotInSubgroup");
      case ZkError.PointReason.Backend b ->
        kind("Backend", "operation", b.operation().wire(), "status", (long) b.status(), "inputWidth", b.inputWidth());
    };
  }

  static Map<String, Object> zk(ZkError e) {
    return switch (e) {
      case ZkError.Malformed m -> kind("Malformed", "reason", zkMalformed(m.reason()));
      case ZkError.InvalidPoint p -> kind("InvalidPoint", "reason", zkPoint(p.reason()));
      case ZkError.TypeMismatch t -> kind("TypeMismatch");
    };
  }

  static Map<String, Object> groth16(Groth16Error e) {
    return switch (e) {
      case Groth16Error.Malformed m -> kind("Malformed", "reason", switch (m.reason()) {
        case Groth16Error.MalformedReason.Width w -> kind("Width", "subject", w.subject().wire(), "expected", w.expected(), "actual", w.actual());
        case Groth16Error.MalformedReason.EmptyIc x -> kind("EmptyIc");
        case Groth16Error.MalformedReason.NonCanonical n -> kind("NonCanonical", "coordinate", n.coordinate().wire());
        case Groth16Error.MalformedReason.InputCount c -> kind("InputCount", "expected", c.expected(), "actual", c.actual());
        case Groth16Error.MalformedReason.Curve c -> kind("Curve", "reason", zkMalformed(c.reason()));
      });
      case Groth16Error.InvalidProof p -> kind("InvalidProof", "reason", switch (p.reason()) {
        case Groth16Error.InvalidReason.Identity i -> kind("Identity", "point", i.point().wire());
        case Groth16Error.InvalidReason.InputNotInField n -> kind("InputNotInField", "index", n.index());
        case Groth16Error.InvalidReason.Curve c -> kind("Curve", "reason", zkPoint(c.reason()));
      });
      case Groth16Error.PairingCheckFailed f -> kind("PairingCheckFailed");
      case Groth16Error.Rejected r -> kind("Rejected", "framing", r.framing().wire());
      case Groth16Error.TypeMismatch t -> kind("TypeMismatch");
    };
  }

  /** A row's outcome, read: its literal, or its refusal. */
  static Object row(Value.Map row, String key) {
    return plain(V.get(row, key));
  }

  /** Every element of a list, read. */
  static List<Object> plains(List<Value> values) {
    return values.stream().map(ErrorWire::plain).toList();
  }
}
