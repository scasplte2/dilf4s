"""The JLVM's outcome and its refused read, as the native module builds them."""

from dataclasses import dataclass
from typing import final

from dilf4s._native import Value
from dilf4s._result import Result
from dilf4s.errors.jlvm import JlvmError


@final
@dataclass(frozen=True, slots=True)
class Outcome:
    """An evaluation's outcome: the gas it used whether it succeeded or failed, and its value or error.

    Attributes:
        gas_used: The gas used; out of gas, the whole limit.
        result: `Ok` of the value, or `Err` of the error (its kind, and for the operation-level kinds its `op`, and for
            `Crypto` its `cause`, are normative).
    """

    gas_used: int
    result: Result[Value, JlvmError]


@final
@dataclass(frozen=True, slots=True)
class Refused:
    """A read of a program as given that `compile` refused, with the gas its charges took (jlvm.md section 7).

    Attributes:
        error: The refusal: the gas limit's, a charge past the limit (`OutOfGas`), or the program's.
        gas_used: The gas the charges before the refusal took; out of gas, the whole limit.
    """

    error: JlvmError
    gas_used: int
