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

  /** The kind, as the schema and the vectors name it. */
  String kind();

  /** {@code Encoding}. */
  record Encoding(String context, String reason) implements StoreError {
    @Override
    public String kind() {
      return "Encoding";
    }
  }

  /** {@code NotFound}. */
  record NotFound(long keyBytes, Preview prefix) implements StoreError {
    @Override
    public String kind() {
      return "NotFound";
    }
  }

  /** {@code VersionConflict}. */
  record VersionConflict(long expected, long actual) implements StoreError {
    @Override
    public String kind() {
      return "VersionConflict";
    }
  }

  /** {@code UnknownVersion}. */
  record UnknownVersion(long requested, long latest) implements StoreError {
    @Override
    public String kind() {
      return "UnknownVersion";
    }
  }

  /** {@code Pruned}. */
  record Pruned(long requested, long floor) implements StoreError {
    @Override
    public String kind() {
      return "Pruned";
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
    public String kind() {
      return "Backend";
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
    public String kind() {
      return "Corrupt";
    }
  }

  /** A backend refused to open with a setting it cannot honour; its kind is the backend's, {@code Backend}. */
  record InvalidConfig(ConfigReason reason) implements StoreError {
    @Override
    public String kind() {
      return "Backend";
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
}
