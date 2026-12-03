package xyz.kd5ujc.dilf4s.error;

/** A store failure, as a versioned trie's {@code Store} refusal carries it. */
public sealed interface StoreError
  permits
    StoreError.Encoding,
    StoreError.NotFound,
    StoreError.VersionConflict,
    StoreError.UnknownVersion,
    StoreError.Pruned,
    StoreError.Backend,
    StoreError.Corrupt,
    StoreError.InvalidConfig {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Encoding}: what did not encode or decode, and why, by its typed reason. */
  record Encoding(Context context, EncodingReason reason) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.ENCODING;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return context.label() + ": " + reason.message();
    }
  }

  /** {@code NotFound}. */
  record NotFound(long keyBytes, Preview prefix) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.NOT_FOUND;
    }
  }

  /** {@code VersionConflict}. */
  record VersionConflict(long expected, long actual) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.VERSION_CONFLICT;
    }
  }

  /** {@code UnknownVersion}. */
  record UnknownVersion(long requested, long latest) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.UNKNOWN_VERSION;
    }
  }

  /** {@code Pruned}. */
  record Pruned(long requested, long floor) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.PRUNED;
    }
  }

  /**
   * {@code Backend}: a backend call that failed, with the exception it raised kept as the cause.
   *
   * @param operation the backend call
   * @param cause what the backend raised
   */
  record Backend(BackendOperation operation, Throwable cause) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.BACKEND;
    }

    /**
     * The failure, for presentation: the operation and the cause's message (or its class, when it has none).
     *
     * @return the message
     */
    public String message() {
      String detail = cause.getMessage();
      return operation.label() + ": " + (detail == null ? cause.getClass().getName() : detail);
    }
  }

  /** {@code Corrupt}: stored data the store did not write, by its typed reason. */
  record Corrupt(CorruptionReason reason) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.CORRUPT;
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

  /** {@code InvalidConfig}: a backend refused to open with a setting it cannot honour. */
  record InvalidConfig(ConfigReason reason) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.INVALID_CONFIG;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return "configure " + reason.setting() + ": " + reason.message();
    }
  }

  /** What a store encodes or decodes. */
  enum Context {
    /** A key. */
    KEY("key"),
    /** A value. */
    VALUE("value"),
    /** A namespace. */
    NAMESPACE("namespace"),
    /** A state key. */
    STATE_KEY("state key"),
    /** A version record. */
    VERSION_RECORD("record"),
    /** A trie node's record. */
    TRIE_NODE("node record"),
    /** A Merkle log's state. */
    MERKLE_LOG_STATE("Merkle log state");

    private final String label;

    Context(String label) {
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

  /** Why a store's key, value or record did not encode or decode. */
  sealed interface EncodingReason
    permits
      EncodingReason.FixedWidth,
      EncodingReason.InvalidUtf8,
      EncodingReason.UnterminatedComponent,
      EncodingReason.InvalidEscape,
      EncodingReason.Canonical,
      EncodingReason.Decode,
      EncodingReason.Hash,
      EncodingReason.EncodedSize,
      EncodingReason.StateKey,
      EncodingReason.NamespaceCharacters,
      EncodingReason.NamespaceBytes {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** {@code actual} bytes where exactly {@code expected} are stored. */
    record FixedWidth(long expected, long actual) implements EncodingReason {
      @Override
      public String message() {
        return "expected " + expected + " bytes, got " + actual;
      }
    }

    /** Bytes that are not UTF-8. */
    record InvalidUtf8() implements EncodingReason {
      @Override
      public String message() {
        return "invalid UTF-8";
      }
    }

    /** A key component without its terminator. */
    record UnterminatedComponent() implements EncodingReason {
      @Override
      public String message() {
        return "unterminated component";
      }
    }

    /** A key component with an escape it does not define. */
    record InvalidEscape() implements EncodingReason {
      @Override
      public String message() {
        return "invalid escape";
      }
    }

    /** A value the codec refuses, with the codec's refusal. */
    record Canonical(CanonicalError cause) implements EncodingReason {
      @Override
      public String message() {
        return String.valueOf(cause);
      }
    }

    /** A record the decoder refuses, with the decoder's refusal. */
    record Decode(DecodeFailure cause) implements EncodingReason {
      @Override
      public String message() {
        return cause.message();
      }
    }

    /** A digest the hash refuses, with the hash's refusal. */
    record Hash(HashError cause) implements EncodingReason {
      @Override
      public String message() {
        return String.valueOf(cause);
      }
    }

    /** A value whose encoding is over the encoder's limit, with the encoder's refusal. */
    record EncodedSize(EncodeError.TooLarge cause) implements EncodingReason {
      @Override
      public String message() {
        return "its encoding is over " + cause.limit() + " bytes";
      }
    }

    /** A state key the key grammar refuses, with its refusal. */
    record StateKey(StateKeyError cause) implements EncodingReason {
      @Override
      public String message() {
        return String.valueOf(cause);
      }
    }

    /** A namespace of {@code actual} characters, more than {@code maximum} UTF-8 bytes can hold. */
    record NamespaceCharacters(int actual, int maximum) implements EncodingReason {
      @Override
      public String message() {
        return actual + " characters, more than " + maximum + " UTF-8 bytes";
      }
    }

    /** A namespace outside {@code minimum..maximum} UTF-8 bytes, previewed. */
    record NamespaceBytes(Preview name, int minimum, int maximum) implements EncodingReason {
      @Override
      public String message() {
        return Diagnostics.quoted(name) + " must be " + minimum + ".." + maximum + " UTF-8 bytes";
      }
    }
  }

  /** A record a store keeps of fixed width. */
  enum StoredRecord {
    /** A version record. */
    VERSION("version record"),
    /** A trie's state. */
    TRIE_STATE("trie state"),
    /** A version index record. */
    VERSION_INDEX("version index record");

    private final String label;

    StoredRecord(String label) {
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

  /** How stored data shows it was not written by the store. */
  sealed interface CorruptionReason
    permits
      CorruptionReason.Width,
      CorruptionReason.VersionRecordCount,
      CorruptionReason.Canonical,
      CorruptionReason.Decode,
      CorruptionReason.Hash,
      CorruptionReason.TrieBranchInvariant,
      CorruptionReason.NodeHashMismatch,
      CorruptionReason.MissingPerfectNode,
      CorruptionReason.SequenceRecordTooShort,
      CorruptionReason.MissingSequenceEntry,
      CorruptionReason.MissingHead,
      CorruptionReason.StoresOutOfStep,
      CorruptionReason.IndexOutOfStep {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A record of {@code actual} bytes, where its width is {@code expected}. */
    record Width(StoredRecord record, long actual, long expected) implements CorruptionReason {
      @Override
      public String message() {
        return record.label() + " has " + actual + " bytes";
      }
    }

    /** {@code actual} version records, where there are {@code expected}. */
    record VersionRecordCount(int actual, int expected) implements CorruptionReason {
      @Override
      public String message() {
        return "expected " + expected + " version records, got " + actual;
      }
    }

    /** A stored value the codec refuses, with what it is and the codec's refusal. */
    record Canonical(Context context, CanonicalError cause) implements CorruptionReason {
      @Override
      public String message() {
        return context.label() + ": " + cause;
      }
    }

    /** A stored record the decoder refuses, with what it is and the decoder's refusal. */
    record Decode(Context context, DecodeFailure cause) implements CorruptionReason {
      @Override
      public String message() {
        return context.label() + ": " + cause.message();
      }
    }

    /** A stored digest the hash refuses, with the hash's refusal. */
    record Hash(HashError cause) implements CorruptionReason {
      @Override
      public String message() {
        return String.valueOf(cause);
      }
    }

    /** A stored node that breaks the branch invariant. */
    record TrieBranchInvariant() implements CorruptionReason {
      @Override
      public String message() {
        return "node violates the branch invariant";
      }
    }

    /** A node stored under {@code expected} that hashes to {@code computed}, both the hex of their digests. */
    record NodeHashMismatch(String expected, String computed) implements CorruptionReason {
      @Override
      public String message() {
        return "node " + expected + " hashes to " + computed;
      }
    }

    /** A perfect subtree's node that is not stored. */
    record MissingPerfectNode(int level, long index) implements CorruptionReason {
      @Override
      public String message() {
        return "missing perfect node (" + level + ", " + index + ")";
      }
    }

    /** A sequence index record of {@code actual} bytes, below its {@code minimum}. */
    record SequenceRecordTooShort(long actual, long minimum) implements CorruptionReason {
      @Override
      public String message() {
        return "sequence index record";
      }
    }

    /** A sequence without its index entry. */
    record MissingSequenceEntry(long sequence) implements CorruptionReason {
      @Override
      public String message() {
        return "no index entry for sequence " + sequence;
      }
    }

    /** A sequence without its head. */
    record MissingHead(long sequence) implements CorruptionReason {
      @Override
      public String message() {
        return "no head at sequence " + sequence;
      }
    }

    /** Stores whose versions disagree. */
    record StoresOutOfStep(long state, long history, long values) implements CorruptionReason {
      @Override
      public String message() {
        return "stores out of step: state " + state + ", history " + history + ", values " + values;
      }
    }

    /** A version index whose entries around {@code sequence} disagree with the head. */
    record IndexOutOfStep(long sequence, boolean currentPresent, boolean nextPresent) implements CorruptionReason {
      @Override
      public String message() {
        return "version index out of step at sequence " + sequence;
      }
    }
  }

  /** A backend call. */
  sealed interface BackendOperation permits BackendOperation.Call, BackendOperation.Open {

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    String label();

    /** A call on an open store. */
    enum Call implements BackendOperation {
      /** Loading the native library. */
      LOAD_LIBRARY("load library"),
      /** {@code compact}. */
      COMPACT("compact"),
      /** {@code get}. */
      GET("get"),
      /** {@code multiGet}. */
      MULTI_GET("multiGet"),
      /** A batch put. */
      BATCH_PUT("batch put"),
      /** A batch delete. */
      BATCH_DELETE("batch delete"),
      /** {@code write}. */
      WRITE("write"),
      /** {@code seek}. */
      SEEK("seek"),
      /** {@code iterate}. */
      ITERATE("iterate"),
      /** {@code status}. */
      STATUS("status");

      private final String label;

      Call(String label) {
        this.label = label;
      }

      @Override
      public String label() {
        return label;
      }
    }

    /** Opening the store at {@code path}. */
    record Open(java.nio.file.Path path) implements BackendOperation {
      @Override
      public String label() {
        return "open " + path;
      }
    }
  }

  /** A backend setting outside the range it works in, with the value given and the least one allowed. */
  sealed interface ConfigReason permits ConfigReason.ScanChunkSize, ConfigReason.BlockCacheBytes {

    /**
     * The setting's name.
     *
     * @return the setting
     */
    String setting();

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** {@code scanChunkSize} below its minimum. */
    record ScanChunkSize(int actual, int minimum) implements ConfigReason {
      @Override
      public String setting() {
        return "scanChunkSize";
      }

      @Override
      public String message() {
        return actual + " is below the minimum " + minimum;
      }
    }

    /** {@code blockCacheBytes} below its minimum. */
    record BlockCacheBytes(long actual, long minimum) implements ConfigReason {
      @Override
      public String setting() {
        return "blockCacheBytes";
      }

      @Override
      public String message() {
        return actual + " is below the minimum " + minimum;
      }
    }
  }

  /** The kinds of {@code StoreError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Encoding}. */
    ENCODING("Encoding"),
    /** {@code NotFound}. */
    NOT_FOUND("NotFound"),
    /** {@code VersionConflict}. */
    VERSION_CONFLICT("VersionConflict"),
    /** {@code UnknownVersion}. */
    UNKNOWN_VERSION("UnknownVersion"),
    /** {@code Pruned}. */
    PRUNED("Pruned"),
    /** {@code Backend}. */
    BACKEND("Backend"),
    /** {@code Corrupt}. */
    CORRUPT("Corrupt"),
    /** {@code InvalidConfig}. */
    INVALID_CONFIG("InvalidConfig");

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
