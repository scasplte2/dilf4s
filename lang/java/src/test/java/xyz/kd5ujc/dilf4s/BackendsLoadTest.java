package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static xyz.kd5ujc.dilf4s.V.*;

import cats.effect.SyncIO;
import cats.effect.SyncIO$;
import scala.util.Either;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.LoadError;
import xyz.kd5ujc.dilf4s.internal.Natives;

/**
 * {@link Backends#load}: it loads here, once per process; and, through its seam, a load that does not link (a {@code
 * LinkageError}, which the effect runtime rethrows) and one that fails (a non-fatal exception, held by {@code attempt})
 * each become the {@link LoadError} naming the backend, never an exception.
 */
public class BackendsLoadTest {

  @Test
  void loadsOnceHere() {
    final Result<Backends, LoadError> first = Backends.load();
    assertAll(
      () -> assertTrue(first.isOk(), "the backends load on this platform: " + first),
      () -> assertSame(first, Backends.load(), "a second call returns the outcome of the first, not a second load"),
      () -> assertEquals(true, ok(Ed25519.fromSeed(new byte[32]).flatMap(p -> Ed25519.sign(p.signingKey(), new byte[0])), "sign").length == 64, "and the API runs")
    );
  }

  /** A load that throws {@code e} when it runs (a SyncIO's delay rethrows what is fatal, and attempt holds the rest). */
  private static <T> SyncIO<Either<Throwable, T>> throwing(Throwable e) {
    return SyncIO$.MODULE$.<T>delay(() -> sneaky(e)).attempt();
  }

  @SuppressWarnings("unchecked")
  private static <T, X extends Throwable> T sneaky(Throwable e) throws X {
    throw (X) e;
  }

  @Test
  void aLoadThatDoesNotLinkIsUnlinked() {
    final UnsatisfiedLinkError missing = new UnsatisfiedLinkError("no secp256k1-jni in java.library.path");
    final ExceptionInInitializerError gnark = new ExceptionInInitializerError("gnark");
    final Result<Backends, LoadError> secp = Backends.loadWith(new Backends.Loads(throwing(missing), Natives.bls(), Natives.jlvm()));
    final Result<Backends, LoadError> jlvm = Backends.loadWith(new Backends.Loads(Natives.secp256k1(), Natives.bls(), throwing(gnark)));
    assertAll(
      () -> assertEquals(new LoadError.Unlinked(LoadError.Backend.SECP256K1, missing), err(secp, "secp")),
      () -> assertEquals(new LoadError.Unlinked(LoadError.Backend.JLVM, gnark), err(jlvm, "jlvm")),
      () -> assertSame(missing, err(secp, "secp").cause(), "the linkage error is the cause, kept whole")
    );
  }

  @Test
  void aLoadThatFailsIsFailed() {
    final IllegalStateException selfCheck = new IllegalStateException("blst self-check failed");
    final UnsupportedOperationException platform = new UnsupportedOperationException();
    final Result<Backends, LoadError> bls = Backends.loadWith(new Backends.Loads(Natives.secp256k1(), throwing(selfCheck), Natives.jlvm()));
    final Result<Backends, LoadError> unsupported = Backends.loadWith(new Backends.Loads(Natives.secp256k1(), Natives.bls(), throwing(platform)));
    assertAll(
      () -> assertEquals(new LoadError.Failed(LoadError.Backend.BLS12_381, selfCheck), err(bls, "bls")),
      () -> assertEquals(new LoadError.Failed(LoadError.Backend.JLVM, platform), err(unsupported, "no message")),
      () -> assertSame(selfCheck, err(bls, "bls").cause(), "the failure is the cause, kept whole")
    );
  }

  @Test
  void theFirstFailureStopsTheRest() {
    final Result<Backends, LoadError> both = Backends.loadWith(new Backends.Loads(throwing(new IllegalStateException("one")), throwing(new UnsatisfiedLinkError("two")), Natives.jlvm()));
    assertEquals(LoadError.Backend.SECP256K1, err(both, "both").backend(), "secp256k1 loads first");
  }

  /** Presentation only: the message renders the backend and the cause, and nothing reads it back. */
  @Test
  void theMessageRendersTheCause() {
    assertAll(
      () -> assertEquals(
        "BLS12_381: java.lang.IllegalStateException: blst self-check failed",
        new LoadError.Failed(LoadError.Backend.BLS12_381, new IllegalStateException("blst self-check failed")).message()
      ),
      () -> assertEquals("JLVM: java.lang.UnsupportedOperationException", new LoadError.Failed(LoadError.Backend.JLVM, new UnsupportedOperationException()).message())
    );
  }
}
