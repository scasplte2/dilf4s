import Jlvm.Json

/-
Reading a vector file, for the two checkers.
-/

namespace Jlvm

/-- Why a vector file cannot be read. -/
inductive FileError where
  | file (path : String) (cause : IO.Error)
  | json (path : String) (cause : Json.Error)
  /-- No vector file holds a null member, and `Json.toCanonical` would drop one from a record it compares. -/
  | nullMember (path : String)
  /-- The JLVM's cases have no default gas limit. -/
  | noGasLimit (path : String)

def FileError.render : FileError → String
  | .file path cause => s!"{path}: {cause}"
  | .json path cause => s!"{path}: {repr cause}"
  | .nullMember path => s!"{path}: a null member"
  | .noGasLimit path => s!"{path}: no gasLimit"

/-- A group of checks: whether they all pass, or the file that stopped it. -/
abbrev Run := ExceptT FileError IO

def readFile (path : String) : Run Json.Json := do
  match ← (IO.FS.readFile path).toBaseIO with
  | .error e => throw (.file path e)
  | .ok text => match Json.parse text with
    | .ok j => if Json.hasNullMember j then throw (.nullMember path) else pure j
    | .error e => throw (.json path e)

end Jlvm
