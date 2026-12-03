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

  /** {@code Encoding}. */
  record Encoding(String context, String reason) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.ENCODING;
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

  /** {@code Corrupt}. */
  record Corrupt(String reason) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.CORRUPT;
    }
  }

  /** A backend refused to open with a setting it cannot honour; its kind is the backend's, {@code Backend}. */
  record InvalidConfig(ConfigReason reason) implements StoreError {
    @Override
    public Kind kind() {
      return Kind.BACKEND;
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
    CORRUPT("Corrupt");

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
