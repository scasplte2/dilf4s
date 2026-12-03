package xyz.kd5ujc.dilf4s;

import java.util.Collection;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.function.BooleanSupplier;
import java.util.function.Function;
import java.util.function.Supplier;

import xyz.kd5ujc.dilf4s.error.Argument;

/**
 * A call's arguments checked for null: each in O(1), in the order given, then the parts of each (a collection's
 * elements, a record's components), each check run only while every one before it has passed. The first that fails
 * is the absent argument, by its role. A call with a fixed-cost check of its own (a count, a range, a width) runs it
 * between the two, so no element is read before it: {@code Args.of(...).then(refusal, check).flatMap(ok ->
 * Args.present().each(...).then(refusal, call))}. Internal to this package.
 *
 * @param absent the first argument found null, if one was
 */
record Args(Optional<Argument> absent) {

  private static final Args PRESENT = new Args(Optional.empty());

  /** No argument yet: for the parts a call checks after a fixed-cost check of its own. */
  static Args present() {
    return PRESENT;
  }

  /** The first argument: {@code role} if {@code value} is null. */
  static Args of(Argument role, Object value) {
    return PRESENT.and(role, value);
  }

  /** The next argument: {@code role} if {@code value} is null, unless one before it was. */
  Args and(Argument role, Object value) {
    return absent.isPresent() || value != null ? this : new Args(Optional.of(role));
  }

  /** {@code role} if a part of its argument is null, by {@code holdsNull}, which runs only if nothing before it failed. */
  Args parts(Argument role, BooleanSupplier holdsNull) {
    return absent.isPresent() || !holdsNull.getAsBoolean() ? this : new Args(Optional.of(role));
  }

  /** {@code role} if an element of {@code values} (checked present before) is null. */
  Args each(Argument role, Collection<?> values) {
    return parts(role, () -> values.stream().anyMatch(Objects::isNull));
  }

  /** {@code role} if an entry of {@code entries} (checked present before), its key or its value is null. */
  Args entries(Argument role, Collection<? extends Map.Entry<?, ?>> entries) {
    return parts(role, () -> entries.stream().anyMatch(Args::holdsNull));
  }

  /** {@code role} if a key or a value of {@code map} (checked present before) is null. */
  Args entries(Argument role, Map<?, ?> map) {
    return parts(role, () -> map.entrySet().stream().anyMatch(Args::holdsNull));
  }

  private static boolean holdsNull(Map.Entry<?, ?> e) {
    return e == null || e.getKey() == null || e.getValue() == null;
  }

  /** The refusal of the absent argument, or, if none is absent, what {@code call} gives. */
  <T, E> Result<T, E> then(Function<Argument, ? extends E> refusal, Supplier<Result<T, E>> call) {
    return absent.<Result<T, E>>map(a -> Result.err(refusal.apply(a))).orElseGet(call);
  }
}
