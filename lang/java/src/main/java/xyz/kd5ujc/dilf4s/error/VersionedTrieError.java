package xyz.kd5ujc.dilf4s.error;

/** A versioned trie refusal ({@code docs/specs/versioned-trie.md}), versions named by their keys' hex, or a null argument ({@link TypeMismatch}). */
public sealed interface VersionedTrieError
  permits
    VersionedTrieError.Key,
    VersionedTrieError.InvalidVersion,
    VersionedTrieError.Empty,
    VersionedTrieError.VersionNotIncreasing,
    VersionedTrieError.VersionConflict,
    VersionedTrieError.CommitRewrite,
    VersionedTrieError.NotRetained,
    VersionedTrieError.UnknownVersion,
    VersionedTrieError.RootMismatch,
    VersionedTrieError.NotCovered,
    VersionedTrieError.Malformed,
    VersionedTrieError.TooLarge,
    VersionedTrieError.TooDeep,
    VersionedTrieError.Store,
    VersionedTrieError.Trie,
    VersionedTrieError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Key}. */
  record Key(StateKeyError error) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.KEY;
    }
  }

  /** {@code InvalidVersion}: a version, or a version key's width, that the keys cannot hold. */
  record InvalidVersion(VersionRefusal reason) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_VERSION;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return reason.message();
    }
  }

  /** {@code Empty}. */
  record Empty() implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.EMPTY;
    }
  }

  /** {@code VersionNotIncreasing}. */
  record VersionNotIncreasing(String head, String next) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.VERSION_NOT_INCREASING;
    }
  }

  /** {@code VersionConflict}. */
  record VersionConflict(java.util.Optional<String> expected, java.util.Optional<String> actual) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.VERSION_CONFLICT;
    }
  }

  /** {@code CommitRewrite}. */
  record CommitRewrite(String version) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.COMMIT_REWRITE;
    }
  }

  /** {@code NotRetained}. */
  record NotRetained(String version) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.NOT_RETAINED;
    }
  }

  /** {@code UnknownVersion}. */
  record UnknownVersion(String version) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.UNKNOWN_VERSION;
    }
  }

  /**
   * {@code RootMismatch}: which root disagreed, and both roots as the hex of their digests, each empty when absent.
   *
   * @param component which root
   * @param expected the root expected, if there is one
   * @param computed the root the proof gives, if there is one
   */
  record RootMismatch(RootComponent component, java.util.Optional<String> expected, java.util.Optional<String> computed)
    implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.ROOT_MISMATCH;
    }

    /**
     * The refusal, for presentation: an absent root reads {@code none}.
     *
     * @return the message
     */
    public String message() {
      return "the proof's " + component.wire() + " root is " + computed.orElse("none") + ", not " + expected.orElse("none");
    }
  }

  /** {@code NotCovered}: what a verified proof was asked that it does not reach. */
  record NotCovered(ProofQuery query) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.NOT_COVERED;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return query.message();
    }
  }

  /** {@code Malformed}: a proof, delta or snapshot that does not decode or breaks its structure, by its typed reason. */
  record Malformed(MalformedReason reason) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return reason.message();
    }
  }

  /** {@code TooLarge}: what was measured, and the limit it is over. */
  record TooLarge(LimitSubject subject, long limit) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TOO_LARGE;
    }
  }

  /** {@code TooDeep}: what was measured, its depth, and the limit it is over. */
  record TooDeep(LimitSubject subject, long depth, long limit) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TOO_DEEP;
    }
  }

  /** {@code Store}. */
  record Store(StoreError error) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.STORE;
    }
  }

  /** {@code Trie}. */
  record Trie(TrieError error) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TRIE;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** How a version key is read: by the trie's configured width, as an unsigned {@code long}, or as bytes. */
  enum VersionKeyFormat {
    /** The trie's configured width. */
    CONFIGURED,
    /** An unsigned {@code long}. */
    UNSIGNED_LONG,
    /** Bytes. */
    BYTES
  }

  /** A version, or a version key's width, that the keys cannot hold. */
  sealed interface VersionRefusal
    permits VersionRefusal.Width, VersionRefusal.EncodedWidth, VersionRefusal.ValueRange, VersionRefusal.EncodedRange {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A width of {@code actual} bytes outside {@code 1..maximum}. */
    record Width(VersionKeyFormat format, int actual, int maximum) implements VersionRefusal {
      @Override
      public String message() {
        return switch (format) {
          case CONFIGURED -> "a version key's width must be 1.." + maximum + ", not " + actual;
          case UNSIGNED_LONG -> "a Long version key is 1.." + maximum + " bytes, not " + actual;
          case BYTES -> "a bytes version key is 1.." + maximum + " bytes, not " + actual;
        };
      }
    }

    /** A version key of {@code actual} bytes, where the width is {@code expected}. */
    record EncodedWidth(int expected, long actual) implements VersionRefusal {
      @Override
      public String message() {
        return "a version key is " + expected + " bytes, got " + actual;
      }
    }

    /** A version outside {@code 0..maximum}. */
    record ValueRange(long value, long maximum) implements VersionRefusal {
      @Override
      public String message() {
        return "version " + value + " is outside 0.." + maximum;
      }
    }

    /** A version key, as its hex, that spells a version over {@code maximum}. */
    record EncodedRange(String bytes, long maximum) implements VersionRefusal {
      @Override
      public String message() {
        return "version " + bytes + " exceeds " + maximum;
      }
    }
  }

  /** A part of a versioned-trie proof. */
  enum ProofPart {
    /** The top trie's proof. */
    TOP("top"),
    /** The state trie's proof. */
    STATE("state"),
    /** The history trie's proof. */
    HISTORY("history");

    private final String label;

    ProofPart(String label) {
      this.label = label;
    }

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    public String label() {
      return label;
    }
  }

  /** A slot of the top trie ({@code docs/specs/versioned-trie.md} section 3). */
  enum TopSlot {
    /** The version key. */
    VERSION("version"),
    /** The state root. */
    STATE_ROOT("stateRoot"),
    /** The history root. */
    HISTORY_ROOT("historyRoot");

    private final String wire;

    TopSlot(String wire) {
      this.wire = wire;
    }

    /**
     * Its name as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire name
     */
    public String wire() {
      return wire;
    }
  }

  /** What a verified proof was asked that it does not reach: keys previewed, versions by their keys' hex. */
  sealed interface ProofQuery
    permits
      ProofQuery.Key,
      ProofQuery.Namespace,
      ProofQuery.StateRange,
      ProofQuery.TopSlot,
      ProofQuery.Version,
      ProofQuery.HistoryFromHead,
      ProofQuery.Versions,
      ProofQuery.HistoryThrough {

    /**
     * The query, for presentation.
     *
     * @return the message
     */
    String message();

    /** A state key. */
    record Key(Preview key) implements ProofQuery {
      @Override
      public String message() {
        return "key " + Diagnostics.brief(key);
      }
    }

    /** A namespace's keys. */
    record Namespace(Preview namespace) implements ProofQuery {
      @Override
      public String message() {
        return "namespace " + Diagnostics.brief(namespace);
      }
    }

    /** The state keys from {@code from}, up to {@code until} if bounded. */
    record StateRange(Preview from, java.util.Optional<Preview> until) implements ProofQuery {
      @Override
      public String message() {
        return "range [" + Diagnostics.brief(from) + ", " + until.map(Diagnostics::brief).orElse("") + ")";
      }
    }

    /** A slot of the top trie. */
    record TopSlot(VersionedTrieError.TopSlot slot) implements ProofQuery {
      @Override
      public String message() {
        return "top slot " + slot.wire();
      }
    }

    /** A version, by its key. */
    record Version(String key) implements ProofQuery {
      @Override
      public String message() {
        return "version " + key;
      }
    }

    /** The history from the head's version up. */
    record HistoryFromHead() implements ProofQuery {
      @Override
      public String message() {
        return "history from the head version up";
      }
    }

    /** The versions from {@code from}, up to {@code until} if bounded. */
    record Versions(String from, java.util.Optional<String> until) implements ProofQuery {
      @Override
      public String message() {
        return "versions [" + from + ", " + until.orElse("") + ")";
      }
    }

    /** The history up to {@code version}. */
    record HistoryThrough(String version) implements ProofQuery {
      @Override
      public String message() {
        return "history up to " + version;
      }
    }
  }

  /** What a snapshot reader's budget limits ({@code docs/specs/versioned-trie.md} section 7). */
  enum SnapshotResource {
    /** State entries plus history entries. */
    ITEMS("a snapshot's items"),
    /** Each state entry's key and canonical CBOR value, plus each history entry's version key and state root. */
    BYTES("a snapshot's bytes");

    private final String message;

    SnapshotResource(String message) {
      this.message = message;
    }

    /**
     * Its name, for presentation.
     *
     * @return the message
     */
    public String message() {
      return message;
    }
  }

  /** What a {@code TooLarge} or {@code TooDeep} refusal measured. */
  sealed interface LimitSubject
    permits
      LimitSubject.Proof,
      LimitSubject.Delta,
      LimitSubject.SnapshotChunk,
      LimitSubject.ValueCommitment,
      LimitSubject.StateValue,
      LimitSubject.SnapshotTotal {

    /**
     * Its name, for presentation.
     *
     * @return the message
     */
    String message();

    /** A proof. */
    record Proof() implements LimitSubject {
      @Override
      public String message() {
        return "the proof";
      }
    }

    /** A delta. */
    record Delta() implements LimitSubject {
      @Override
      public String message() {
        return "the delta";
      }
    }

    /** A snapshot chunk. */
    record SnapshotChunk() implements LimitSubject {
      @Override
      public String message() {
        return "a snapshot chunk";
      }
    }

    /** A value's commitment. */
    record ValueCommitment() implements LimitSubject {
      @Override
      public String message() {
        return "the value's commitment";
      }
    }

    /** A state value, by its key. */
    record StateValue(Preview key) implements LimitSubject {
      @Override
      public String message() {
        return "the value of " + Diagnostics.brief(key);
      }
    }

    /** A snapshot chunk that would take a reader's total of {@code resource} to {@code reached}, over its budget. */
    record SnapshotTotal(SnapshotResource resource, long reached) implements LimitSubject {
      @Override
      public String message() {
        return resource.message();
      }
    }
  }

  /** Which part of a snapshot a chunk holds. */
  enum SnapshotPart {
    /** State entries. */
    STATE("state"),
    /** History entries. */
    HISTORY("history");

    private final String label;

    SnapshotPart(String label) {
      this.label = label;
    }

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    public String label() {
      return label;
    }
  }

  /** Why a snapshot's chunks are not the trusted head's state and history: keys previewed, versions by their keys' hex. */
  sealed interface SnapshotRefusal
    permits
      SnapshotRefusal.UntrustedHead,
      SnapshotRefusal.MissingInitialHead,
      SnapshotRefusal.RepeatedHead,
      SnapshotRefusal.AfterHeadVersion,
      SnapshotRefusal.StateAfterHistory,
      SnapshotRefusal.WrongHeadStateRoot,
      SnapshotRefusal.IncompleteHistory,
      SnapshotRefusal.ChunkSize,
      SnapshotRefusal.NullValue,
      SnapshotRefusal.KeysOutOfOrder,
      SnapshotRefusal.VersionsOutOfOrder,
      SnapshotRefusal.VersionAfterHead {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A snapshot whose head is not the trusted head. */
    record UntrustedHead() implements SnapshotRefusal {
      @Override
      public String message() {
        return "its head is not the trusted head";
      }
    }

    /** A snapshot that does not start with its head. */
    record MissingInitialHead() implements SnapshotRefusal {
      @Override
      public String message() {
        return "it starts with its head";
      }
    }

    /** A snapshot with more than one head. */
    record RepeatedHead() implements SnapshotRefusal {
      @Override
      public String message() {
        return "it has one head";
      }
    }

    /** History after the head version. */
    record AfterHeadVersion() implements SnapshotRefusal {
      @Override
      public String message() {
        return "nothing follows the head version";
      }
    }

    /** State entries after the history. */
    record StateAfterHistory() implements SnapshotRefusal {
      @Override
      public String message() {
        return "state entries precede the history";
      }
    }

    /** A head version with another state root. */
    record WrongHeadStateRoot() implements SnapshotRefusal {
      @Override
      public String message() {
        return "the head version has another state root";
      }
    }

    /** A snapshot that ends before the head version. */
    record IncompleteHistory() implements SnapshotRefusal {
      @Override
      public String message() {
        return "it ends before the head version";
      }
    }

    /** A chunk of {@code actual} items outside {@code 1..maximum}. */
    record ChunkSize(SnapshotPart part, int actual, int maximum) implements SnapshotRefusal {
      @Override
      public String message() {
        return "a " + part.label() + " chunk holds 1.." + maximum + " items, not " + actual;
      }
    }

    /** A state entry whose value is null. */
    record NullValue(Preview key) implements SnapshotRefusal {
      @Override
      public String message() {
        return Diagnostics.brief(key) + " is null";
      }
    }

    /** A state key that does not follow the one before. */
    record KeysOutOfOrder(Preview previous, Preview next) implements SnapshotRefusal {
      @Override
      public String message() {
        return "key " + Diagnostics.brief(next) + " does not follow " + Diagnostics.brief(previous);
      }
    }

    /** A version that does not follow the one before. */
    record VersionsOutOfOrder(String previous, String next) implements SnapshotRefusal {
      @Override
      public String message() {
        return "version " + next + " does not follow " + previous;
      }
    }

    /** A version after the head's. */
    record VersionAfterHead(String version) implements SnapshotRefusal {
      @Override
      public String message() {
        return "version " + version + " is after the head";
      }
    }
  }

  /** Which digest a {@link MalformedReason.Digest} refused: one inside a decoded record, the trusted root, or a state root. */
  enum DigestSubject {
    /** A digest inside a decoded record. */
    ENCODED,
    /** The trusted root. */
    ROOT,
    /** A state root: a head's, or a history entry's. */
    STATE_ROOT
  }

  /** Why a proof, delta or snapshot is malformed: keys previewed, versions by their keys' hex. */
  sealed interface MalformedReason
    permits
      MalformedReason.Canonical,
      MalformedReason.Decode,
      MalformedReason.Digest,
      MalformedReason.ProofWeight,
      MalformedReason.MissingProof,
      MalformedReason.WrongTopSlot,
      MalformedReason.MissingVersion,
      MalformedReason.InvalidHeadHistory,
      MalformedReason.HistoricalProofForCurrent,
      MalformedReason.MissingAsOfStateRoot,
      MalformedReason.WriteRemoveOverlap,
      MalformedReason.DuplicateWrite,
      MalformedReason.VersionMismatch,
      MalformedReason.WrongHistoricalStateRoot,
      MalformedReason.CommittedVersionClaimedAbsent,
      MalformedReason.AbsentVersionClaimedPresent,
      MalformedReason.AnswerAfterTarget,
      MalformedReason.WrongAsOfHistory,
      MalformedReason.NullUpsert,
      MalformedReason.Snapshot {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A record the codec cannot encode, with the codec's refusal. */
    record Canonical(CanonicalError cause) implements MalformedReason {
      @Override
      public String message() {
        return String.valueOf(cause);
      }
    }

    /** A record the codec cannot decode, with the decoder's refusal. */
    record Decode(DecodeFailure cause) implements MalformedReason {
      @Override
      public String message() {
        return cause.message();
      }
    }

    /** A digest of the wrong length for the hash, with the hash's refusal and which digest it is. */
    record Digest(HashError cause, DigestSubject subject) implements MalformedReason {
      @Override
      public String message() {
        return switch (subject) {
          case ENCODED -> String.valueOf(cause);
          case ROOT -> "root: " + cause;
          case STATE_ROOT -> "a state root: " + cause;
        };
      }
    }

    /** An input heavier than {@code limit}, refused before it is decoded. */
    record ProofWeight(long limit) implements MalformedReason {
      @Override
      public String message() {
        return "the input weighs over " + limit;
      }
    }

    /** A proof without one of its parts. */
    record MissingProof(ProofPart part) implements MalformedReason {
      @Override
      public String message() {
        return "the proof has no " + part.label() + " proof";
      }
    }

    /** A top slot that does not hold the head's value. */
    record WrongTopSlot(TopSlot slot) implements MalformedReason {
      @Override
      public String message() {
        return "top slot " + slot.wire() + " does not hold the head's value";
      }
    }

    /** A historical proof that names no version. */
    record MissingVersion() implements MalformedReason {
      @Override
      public String message() {
        return "the proof names no version";
      }
    }

    /** A history trie that does not end at the head version with the head's state root. */
    record InvalidHeadHistory() implements MalformedReason {
      @Override
      public String message() {
        return "the history trie does not end at the head version with the head's state root";
      }
    }

    /** A historical proof given for the current state. */
    record HistoricalProofForCurrent() implements MalformedReason {
      @Override
      public String message() {
        return "a historical proof is not about the current state";
      }
    }

    /** An as-of answer without its state root. */
    record MissingAsOfStateRoot() implements MalformedReason {
      @Override
      public String message() {
        return "an as-of answer names its state root";
      }
    }

    /** A delta that both writes and removes a key. */
    record WriteRemoveOverlap() implements MalformedReason {
      @Override
      public String message() {
        return "a key is both written and removed";
      }
    }

    /** A delta that writes a key twice. */
    record DuplicateWrite() implements MalformedReason {
      @Override
      public String message() {
        return "a key is written twice";
      }
    }

    /** A proof about version {@code actual}, where {@code expected} was asked. */
    record VersionMismatch(String actual, String expected) implements MalformedReason {
      @Override
      public String message() {
        return "the proof is about version " + actual + ", not " + expected;
      }
    }

    /** A history that holds another state root for {@code version}. */
    record WrongHistoricalStateRoot(String version) implements MalformedReason {
      @Override
      public String message() {
        return "history holds another state root for " + version;
      }
    }

    /** A committed version the proof claims is not. */
    record CommittedVersionClaimedAbsent(String version) implements MalformedReason {
      @Override
      public String message() {
        return "version " + version + " is committed; the proof claims it is not";
      }
    }

    /** A version not committed, for which the proof claims a state. */
    record AbsentVersionClaimedPresent(String version) implements MalformedReason {
      @Override
      public String message() {
        return "version " + version + " is not committed; the proof claims a state";
      }
    }

    /** An as-of answer after its target version. */
    record AnswerAfterTarget(String answer, String target) implements MalformedReason {
      @Override
      public String message() {
        return "the answer " + answer + " is after " + target;
      }
    }

    /** A history up to {@code target} that is not the claimed answer. */
    record WrongAsOfHistory(String target) implements MalformedReason {
      @Override
      public String message() {
        return "the history up to " + target + " is not the claimed answer";
      }
    }

    /** A delta that upserts a key as null. */
    record NullUpsert(Preview key) implements MalformedReason {
      @Override
      public String message() {
        return Diagnostics.brief(key) + " is upserted as null";
      }
    }

    /** A snapshot that is not the trusted head's state and history, by how. */
    record Snapshot(SnapshotRefusal cause) implements MalformedReason {
      @Override
      public String message() {
        return "snapshot: " + cause.message();
      }
    }
  }

  /** The kinds of {@code VersionedTrieError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Key}. */
    KEY("Key"),
    /** {@code InvalidVersion}. */
    INVALID_VERSION("InvalidVersion"),
    /** {@code Empty}. */
    EMPTY("Empty"),
    /** {@code VersionNotIncreasing}. */
    VERSION_NOT_INCREASING("VersionNotIncreasing"),
    /** {@code VersionConflict}. */
    VERSION_CONFLICT("VersionConflict"),
    /** {@code CommitRewrite}. */
    COMMIT_REWRITE("CommitRewrite"),
    /** {@code NotRetained}. */
    NOT_RETAINED("NotRetained"),
    /** {@code UnknownVersion}. */
    UNKNOWN_VERSION("UnknownVersion"),
    /** {@code RootMismatch}. */
    ROOT_MISMATCH("RootMismatch"),
    /** {@code NotCovered}. */
    NOT_COVERED("NotCovered"),
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code TooLarge}. */
    TOO_LARGE("TooLarge"),
    /** {@code TooDeep}. */
    TOO_DEEP("TooDeep"),
    /** {@code Store}. */
    STORE("Store"),
    /** {@code Trie}. */
    TRIE("Trie"),
    /** {@code TypeMismatch}: a null argument ({@link SchemaReason.ArgumentType}). */
    TYPE_MISMATCH("TypeMismatch");

    private final String wire;

    Kind(String wire) {
      this.wire = wire;
    }

    /**
     * The kind's name as the schema and the vectors write it: for presentation and the wire, never to branch on.
     *
     * @return the wire name
     */
    public String wire() {
      return wire;
    }
  }
}
