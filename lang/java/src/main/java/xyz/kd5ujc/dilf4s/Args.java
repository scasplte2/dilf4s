package xyz.kd5ujc.dilf4s;

import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.OptionalLong;
import java.util.function.BooleanSupplier;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.function.Supplier;
import java.util.stream.LongStream;

import xyz.kd5ujc.dilf4s.error.HostType;
import xyz.kd5ujc.dilf4s.error.SchemaReason;

/**
 * A call's arguments checked for null: each in O(1), in the order given, then the parts of each (a list's elements, a
 * record's components, a map's keys and values), each check run only while every one before it has passed. The first
 * that fails is the refused argument, as the schema's {@code ArgumentType}: the parameter's host type and its position
 * in the method's parameter list (from 0, primitives counted, a receiver not), and for a null list element the
 * element's host type and its index. A call with a fixed-cost check of its own (a count, a range, a width) runs it
 * between the two, so no element is read before it: {@code Args.of(...).then(refusal, check).flatMap(ok ->
 * Args.present().each(...).then(refusal, call))}. Internal to this package.
 *
 * @param refused the first argument found null, if one was
 */
record Args(Optional<SchemaReason.ArgumentType> refused) {

  private static final Args PRESENT = new Args(Optional.empty());

  /** No argument yet: for the parts a call checks after a fixed-cost check of its own. */
  static Args present() {
    return PRESENT;
  }

  /** The first argument: refused as {@code expected} at {@code position} if {@code value} is null. */
  static Args of(int position, HostType expected, Object value) {
    return PRESENT.and(position, expected, value);
  }

  /** The next argument: refused as {@code expected} at {@code position} if {@code value} is null, unless one before it was. */
  Args and(int position, HostType expected, Object value) {
    return refused.isPresent() || value != null ? this : refuse(expected, position, OptionalLong.empty());
  }

  /**
   * The argument at {@code position} (checked present before) as a whole: refused as {@code expected} if
   * {@code holdsNull} finds a null component, run only if nothing before it failed.
   */
  Args parts(int position, HostType expected, BooleanSupplier holdsNull) {
    return refused.isPresent() || !holdsNull.getAsBoolean() ? this : refuse(expected, position, OptionalLong.empty());
  }

  /** The list at {@code position} (checked present before): its first null element, refused as {@code element}. */
  Args each(int position, HostType element, List<?> values) {
    return firstNull(position, element, values, Objects::isNull);
  }

  /** The list of entries at {@code position} (checked present before): its first entry that is null or holds a null. */
  Args entries(int position, HostType element, List<? extends Map.Entry<?, ?>> entries) {
    return firstNull(position, element, entries, Args::holdsNull);
  }

  /** The map at {@code position} (checked present before) as a whole: refused as {@code expected} for a null key or value. */
  Args entries(int position, HostType expected, Map<?, ?> map) {
    return parts(position, expected, () -> map.entrySet().stream().anyMatch(Args::holdsNull));
  }

  /**
   * The first element {@code isNull} finds, by its index: one lazy pass over the list's own iterator, whatever kind of
   * list it is, that ends at that element, reading and copying nothing past it.
   */
  private <T> Args firstNull(int position, HostType element, List<T> values, Predicate<? super T> isNull) {
    if (refused.isPresent()) return this;
    final Iterator<T> elements = values.iterator();
    final OptionalLong index = LongStream.iterate(0L, i -> elements.hasNext(), i -> i + 1).filter(i -> isNull.test(elements.next())).findFirst();
    return index.isPresent() ? refuse(element, position, index) : this;
  }

  private static Args refuse(HostType expected, int position, OptionalLong element) {
    return new Args(Optional.of(new SchemaReason.ArgumentType(expected, position, element)));
  }

  private static boolean holdsNull(Map.Entry<?, ?> e) {
    return e == null || e.getKey() == null || e.getValue() == null;
  }

  /** The refusal of the refused argument, or, if none is refused, what {@code call} gives. */
  <T, E> Result<T, E> then(Function<SchemaReason.ArgumentType, ? extends E> refusal, Supplier<Result<T, E>> call) {
    return refused.<Result<T, E>>map(a -> Result.err(refusal.apply(a))).orElseGet(call);
  }
}
