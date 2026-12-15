package cleaner.model

case class SearchRoot(
  id: String,
  name: String,
  path: String,
  profile: String,
  maxDepth: Int,
  enabled: Boolean,
  exclusions: List[String]
)

case class CleanupRule(
  id: String,
  description: String,
  category: String,
  targetType: String,
  extensions: List[String],
  exactNames: List[String],
  minimumAgeHours: Long,
  retentionDays: Int,
  priority: Int,
  enabled: Boolean
)

case class CleanupProfile(name: String, categories: List[String])

case class Candidate(
  rootId: String,
  path: String,
  relativePath: String,
  objectType: String,
  size: Long,
  category: String,
  ruleId: String,
  reason: String,
  retentionDays: Int,
  lastModified: Long
)

case class ScanReport(
  rootId: String,
  rootPath: String,
  profile: String,
  checkedCount: Int,
  candidates: List[Candidate],
  errorCount: Int
)

case class QuarantineEntry(
  id: String,
  originalPath: String,
  quarantinePath: String,
  rootId: String,
  name: String,
  objectType: String,
  size: Long,
  movedAt: Long,
  retentionDays: Int,
  deleteAfter: Long,
  ruleId: String,
  category: String,
  status: String
)

case class HistoryEntry(
  id: String,
  timestamp: Long,
  operation: String,
  target: String,
  status: String,
  details: String
)

case class AppState(quarantine: List[QuarantineEntry], history: List[HistoryEntry])

case class AppConfig(
  quarantineDirectory: String,
  stateFile: String,
  logFile: String,
  defaultProfile: String,
  defaultRetentionDays: Int,
  followSymbolicLinks: Boolean,
  maximumScanDepth: Int,
  roots: List[SearchRoot],
  profiles: List[CleanupProfile],
  rules: List[CleanupRule]
)

case class ScanSnapshot(candidates: List[Candidate], selected: Set[String], reports: List[ScanReport]) {
  def selectedCandidates: List[Candidate] = candidates.filter(c => selected(c.path))
}
object ScanSnapshot { val empty: ScanSnapshot = ScanSnapshot(List.empty, Set.empty, List.empty) }
case class Session(config: AppConfig, data: AppState, scan: Option[ScanSnapshot]) {
  def candidates: List[Candidate] = scan.map(snapshot => snapshot.candidates).getOrElse(List.empty)
  def selected: List[Candidate] = scan.map(snapshot => snapshot.selectedCandidates).getOrElse(List.empty)
}
