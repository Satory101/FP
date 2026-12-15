package cleaner.model

sealed trait AppError
object AppError {
  case class InvalidInput(field: String, value: String) extends AppError
  case class UnknownChoice(value: String) extends AppError
  case class MissingPath(path: String) extends AppError
  case class NotDirectory(path: String) extends AppError
  case class AccessDenied(path: String) extends AppError
  case class UnsafePath(path: String) extends AppError
  case class DuplicateRoot(id: String) extends AppError
  case class RootNotFound(id: String) extends AppError
  case class ProfileNotFound(name: String) extends AppError
  case class RuleNotFound(id: String) extends AppError
  case class CandidateNotFound(path: String) extends AppError
  case class EntryNotFound(id: String) extends AppError
  case class ObjectChanged(path: String) extends AppError
  case class DestinationExists(path: String) extends AppError
  case class NotExpired(id: String) extends AppError
  case class InsufficientSpace(path: String) extends AppError
  case class InvalidConfig(reason: String) extends AppError
  case class CorruptData(file: String, line: Int, reason: String) extends AppError
  case class IoFailure(operation: String, path: String, detail: String) extends AppError
  case class RollbackFailed(original: AppError, rollback: AppError) extends AppError
  case object NoEnabledRoots extends AppError
  case object NoSelection extends AppError
  case object ActionUnavailable extends AppError
}
