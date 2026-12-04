"""The JLVM's outcome and warnings, as the native module builds them."""

from dataclasses import dataclass
from typing import final

from dilf4s._native import Value
from dilf4s._result import Result
from dilf4s.errors.jlvm import JlvmError
from dilf4s.errors.jlvm_warning import JlvmWarning


@final
@dataclass(frozen=True, slots=True)
class Outcome:
    """An evaluation's outcome: the gas it used whether it succeeded or failed, its value or error, and its warnings.

    Attributes:
        gas_used: The gas used; out of gas, the whole limit.
        result: `Ok` of the value, or `Err` of the error (its kind, and for the operation-level kinds its `op`, and for
            `Crypto` its `cause`, are normative).
        warnings: The distinct warnings, at most `MAX_WARNINGS`.
    """

    gas_used: int
    result: Result[Value, JlvmError]
    warnings: tuple[JlvmWarning, ...]
