package aiskills.cli.commands

import aiskills.core.{*, given}
import GitClone.{CloneError, CloneRequest, CloneSuccess, Interactivity}
import cats.*
import cats.derived.*
import cue4s.*
import scala.util.Try
import aiskills.core.utils.{Dirs, SkillFiles, SkillGroups, SkillHash, SkillMetadata, SkillNames, Skills, Yaml}
import cats.syntax.all.*
import extras.scala.io.syntax.color.*

object Update {

  final case class RepoBranchKey(repo: String, branch: Option[GitBranch]) derives Eq, Show

  enum SwitchBranchChoice derives Eq, Show {
    case KeepBranch, UseDefaultBranch
  }

  final case class ResolvedUpdateSource(cloned: CloneSuccess, branch: Option[GitBranch]) derives Eq, Show

  enum UpdateSourceError derives Eq, Show {
    case CloneFailed(error: CloneError)
    case BranchRetained(branch: GitBranch)
  }

  enum GitUpdateError derives Eq, Show {
    case PreparationFailed(detail: String)
    case ReplacementFailed(detail: String)
    case RollbackFailed(backupPath: os.Path, detail: String)
  }

  /** `Normal` keeps local edits (or asks with terminal input). `OverwriteLocal` replaces only the skills with local
    * edits and handles the other skills as `Normal` does. `Force` replaces every skill.
    */
  enum UpdateMode derives Eq, Show {
    case Normal, OverwriteLocal, Force
  }

  /** The answer to the prompt for a skill with local edits. */
  enum LocalChangeChoice derives Eq, Show {
    case Keep, Overwrite, KeepAll, OverwriteAll
  }

  /** What `update` does with one skill with local edits. */
  enum LocalChangeAction derives Eq, Show {
    case Keep, Overwrite
  }

  /** The answer that applies to all remaining skills with local edits, after "Keep all" or "Overwrite all". */
  enum LocalChangeBulk derives Eq, Show {
    case Undecided, KeepAll, OverwriteAll
  }

  /** Decide what to do with a skill with local edits in `UpdateMode.Normal`. A skill whose source is unchanged is
    * kept without a prompt, and the bulk answer does not apply to it: only `--overwrite-local` replaces it.
    * For the other skills, a bulk answer applies without a prompt. Without terminal input the skill is kept.
    * Otherwise `ask` gives the answer.
    */
  private[commands] def resolveLocalChange(
    source: SourceState,
    bulk: LocalChangeBulk,
    interactivity: Interactivity,
    ask: () => LocalChangeChoice,
  ): (LocalChangeAction, LocalChangeBulk) =
    (source, bulk, interactivity) match {
      case (SourceState.Unchanged, _, _) => (LocalChangeAction.Keep, bulk)
      case (SourceState.Changed | SourceState.Unknown, LocalChangeBulk.KeepAll, _) =>
        (LocalChangeAction.Keep, LocalChangeBulk.KeepAll)
      case (SourceState.Changed | SourceState.Unknown, LocalChangeBulk.OverwriteAll, _) =>
        (LocalChangeAction.Overwrite, LocalChangeBulk.OverwriteAll)
      case (SourceState.Changed | SourceState.Unknown, LocalChangeBulk.Undecided, Interactivity.NotAllowed) =>
        (LocalChangeAction.Keep, LocalChangeBulk.Undecided)
      case (SourceState.Changed | SourceState.Unknown, LocalChangeBulk.Undecided, Interactivity.Allowed) =>
        ask() match {
          case LocalChangeChoice.Keep => (LocalChangeAction.Keep, LocalChangeBulk.Undecided)
          case LocalChangeChoice.Overwrite => (LocalChangeAction.Overwrite, LocalChangeBulk.Undecided)
          case LocalChangeChoice.KeepAll => (LocalChangeAction.Keep, LocalChangeBulk.KeepAll)
          case LocalChangeChoice.OverwriteAll => (LocalChangeAction.Overwrite, LocalChangeBulk.OverwriteAll)
        }
    }

  /** Describe the source state of a skill with local edits. */
  private[commands] def sourceStateText(source: SourceState): String = source match {
    case SourceState.Unchanged => "source unchanged"
    case SourceState.Changed => "source updated"
    case SourceState.Unknown => "source version unknown"
  }

  /** Describe an updated skill: the version change, and whether its local edits were overwritten. */
  private[commands] def updatedDetail(
    recorded: Option[ContentHash],
    latest: Option[ContentHash],
    local: LocalState,
  ): String =
    (local, recorded, latest) match {
      case (LocalState.Modified, Some(r), Some(l)) if r === l => "local changes overwritten"
      case (LocalState.Modified, _, _) => s"${versionChange(recorded, latest)}, local changes overwritten"
      case (LocalState.Clean | LocalState.Unknown, _, _) => versionChange(recorded, latest)
    }

  /** Ask what to do with a skill with local edits. In the native binary, Ctrl+C makes `SigintHandler` stop the
    * process before the prompt returns. If the prompt itself reports the interrupt, this and all remaining skills with
    * local edits are kept.
    */
  private def askLocalChange(skill: Skill, source: SourceState): LocalChangeChoice = {
    val keep         = "Keep                     - keep the local changes"
    val overwrite    = "Overwrite                - replace with the source"
    val keepAll      = "Keep all remaining       - keep the local changes of all remaining skills with a new source"
    val overwriteAll =
      "Overwrite all remaining  - overwrite the local changes of all remaining skills with a new source"
    aiskills.cli.SigintHandler.install()
    Prompts.sync.use { prompts =>
      prompts.singleChoice(
        s"${skillResultText(skill)} has local changes (${sourceStateText(source)}). Overwrite them?".yellow,
        List(keep, overwrite, keepAll, overwriteAll),
      ) match {
        case Completion.Finished(selected) =>
          if selected === overwrite then LocalChangeChoice.Overwrite
          else if selected === keepAll then LocalChangeChoice.KeepAll
          else if selected === overwriteAll then LocalChangeChoice.OverwriteAll
          else LocalChangeChoice.Keep
        case Completion.Fail(CompletionError.Interrupted) =>
          println("Cancelled - keeping the local changes of all remaining skills".yellow)
          LocalChangeChoice.KeepAll
        case Completion.Fail(CompletionError.Error(_)) => LocalChangeChoice.Keep
      }
    }
  }

  /** The options of `update`. An empty `locations` means no scope flag. */
  final case class UpdateOptions(skillNames: List[String], mode: UpdateMode, locations: Set[SkillLocation])
      derives Eq,
        Show

  enum ScopeDecision derives Eq, Show {
    case Use(locations: List[SkillLocation])
    case Resolved(location: SkillLocation)
    case Ask
  }

  final case class ScopeTargets(missing: List[String], targets: List[Skill]) derives Eq, Show

  enum SourceState derives Eq, Show {
    case Unchanged, Changed, Unknown
  }

  enum LocalState derives Eq, Show {
    case Clean, Modified, Unknown
  }

  enum UpdateDecision derives Eq, Show {
    case Replace
    case UpToDate
    case KeepLocalChanges(source: SourceState)
  }

  enum ResultStatus derives Eq, Show {
    case Updated, UpToDate, LocalChanges, Skipped
  }

  /** Compare the recorded source version with the latest one. */
  private[commands] def sourceState(recorded: Option[ContentHash], latest: Option[ContentHash]): SourceState =
    (recorded, latest) match {
      case (Some(r), Some(l)) => if r === l then SourceState.Unchanged else SourceState.Changed
      case (Some(_), None) | (None, Some(_)) | (None, None) => SourceState.Unknown
    }

  /** Compare the hash recorded when aiskills last wrote the skill's files with the files as they are now. */
  private[commands] def localState(recorded: Option[ContentHash], current: Option[ContentHash]): LocalState =
    (recorded, current) match {
      case (Some(r), Some(c)) => if r === c then LocalState.Clean else LocalState.Modified
      case (Some(_), None) | (None, Some(_)) | (None, None) => LocalState.Unknown
    }

  /** Decide what `update` does with a skill. Local edits are overwritten with `UpdateMode.OverwriteLocal` and
    * `UpdateMode.Force`. In `UpdateMode.Normal` they are kept, and a terminal prompt can still overwrite them.
    */
  private[commands] def decideUpdate(mode: UpdateMode, source: SourceState, local: LocalState): UpdateDecision =
    (mode, source, local) match {
      case (UpdateMode.Force, _, _) => UpdateDecision.Replace
      case (UpdateMode.OverwriteLocal, _, LocalState.Modified) => UpdateDecision.Replace
      case (
            UpdateMode.Normal | UpdateMode.OverwriteLocal,
            SourceState.Unchanged,
            LocalState.Clean | LocalState.Unknown
          ) =>
        UpdateDecision.UpToDate
      case (
            UpdateMode.Normal | UpdateMode.OverwriteLocal,
            SourceState.Changed | SourceState.Unknown,
            LocalState.Clean | LocalState.Unknown
          ) =>
        UpdateDecision.Replace
      case (UpdateMode.Normal, s, LocalState.Modified) => UpdateDecision.KeepLocalChanges(s)
    }

  /** The short form of a content hash shown in the result line. */
  private[commands] def shortHash(hash: ContentHash): String = hash.value.take(7)

  /** Describe the version change of an updated skill. */
  private[commands] def versionChange(recorded: Option[ContentHash], latest: Option[ContentHash]): String =
    (recorded, latest) match {
      case (Some(r), Some(l)) => if r === l then "forced" else s"${shortHash(r)} → ${shortHash(l)}"
      case (None, Some(l)) => s"unrecorded → ${shortHash(l)}"
      case (Some(_), None) | (None, None) => "version unknown"
    }

  /** Describe why a skill with local changes was kept. */
  private[commands] def localChangesDetail(source: SourceState): String =
    s"${sourceStateText(source)} - use --overwrite-local to overwrite"

  /** The status label of a result line, padded so every label has the same width. */
  private[commands] def statusLabel(status: ResultStatus): String = {
    def label(emoji: String, text: String): String = s"$emoji ${text.padTo("Local changes:".length, ' ')}"
    status match {
      case ResultStatus.Updated => label("✅", "Updated:")
      case ResultStatus.UpToDate => label("🟩", "Up to date:")
      case ResultStatus.LocalChanges => label("🟨", "Local changes:")
      case ResultStatus.Skipped => label("🟥", "Skipped:")
    }
  }

  /** The skill part of a result line. */
  private[commands] def skillResultText(skill: Skill): String =
    s"${skill.qualifiedName} (${skill.location.toString.toLowerCase}, ${skill.agent.toString}): ${Dirs.displaySkillsDir(skill.agent, skill.location)}"

  /** `checkedAt` is recorded for global skills only, so shared project directories do not change on every run. */
  private[commands] def checkedAtFor(location: SkillLocation, now: String): Option[String] = location match {
    case SkillLocation.Global => now.some
    case SkillLocation.Project => none[String]
  }

  /** Keep the skills in the flag scopes (all skills when no flag is given), then keep the requested names.
    * `missing` holds the requested names that are not in the kept skills. With no requested names, all kept skills are targets.
    */
  private[commands] def scopeTargets(
    skills: List[Skill],
    requested: List[String],
    flagLocations: Set[SkillLocation],
  ): ScopeTargets = {
    val scoped =
      if flagLocations.nonEmpty then skills.filter(s => flagLocations.contains(s.location)) else skills
    if requested.nonEmpty then {
      // Each name is `skill`, `group:skill` or `group`. A name in more than one group is reported as missing.
      val (missing, found) = requested.partitionMap { name =>
        SkillGroups.resolveRef(name, scoped).leftMap {
          case SkillGroups.SkillRefError.NotFound(input) => input
          case SkillGroups.SkillRefError.Ambiguous(input, candidates) =>
            s"$input (in more than one group: ${candidates.mkString(", ")})"
        }
      }
      ScopeTargets(missing = missing, targets = found.flatten.distinct)
    } else ScopeTargets(missing = Nil, targets = scoped)
  }

  /** Decide which scopes to update for the name-matched targets. */
  private[commands] def decideScope(
    targets: List[Skill],
    flagLocations: Set[SkillLocation],
    interactivity: Interactivity,
  ): ScopeDecision =
    if flagLocations.nonEmpty then ScopeDecision.Use(flagLocations.toList.sorted)
    else if interactivity === Interactivity.NotAllowed then ScopeDecision.Use(
      List(SkillLocation.Global, SkillLocation.Project)
    )
    else
      InteractiveHelper.resolveLocations(targets) match {
        case Some(location) => ScopeDecision.Resolved(location)
        case None => ScopeDecision.Ask
      }

  /** Turn a scope decision into locations. Prints the one-scope message with `verb` (for example "Updating") for
    * Resolved, and prompts for Ask.
    */
  private[commands] def resolveScope(decision: ScopeDecision, verb: String): Either[Int, List[SkillLocation]] =
    decision match {
      case ScopeDecision.Use(locations) => locations.asRight
      case ScopeDecision.Resolved(location) =>
        InteractiveHelper.reportLocationResolutionThen(verb, location.some)(_ => List(location).asRight)
      case ScopeDecision.Ask => InteractiveHelper.promptForScope()
    }

  private def printResult(status: ResultStatus, skill: Skill, detail: Option[String]): Unit = {
    val colour: String => String = status match {
      case ResultStatus.Updated => _.green
      case ResultStatus.UpToDate => identity
      case ResultStatus.LocalChanges => _.yellow
      case ResultStatus.Skipped => _.red
    }
    val detailText               = detail.fold("")(d => s" ${colour(s"($d)").bold}")
    println(s"${colour(statusLabel(status)).bold} ${colour(skillResultText(skill))}$detailText")
  }

  /** A skipped skill only gets metadata that changed. For a global skill that is always `checkedAt`. A project
    * skill gets a write only when its source address, authentication method or branch changed, or when a stray
    * `checkedAt` has to be dropped.
    */
  private def recordSkip(skill: Skill, recorded: SkillSourceMetadata, next: SkillSourceMetadata): Unit = {
    val withCheck = next.withCheckedAt(checkedAtFor(skill.location, aiskills.core.utils.isoNow()))
    if withCheck =!= recorded then SkillMetadata.writeSkillMetadata(skill.path, withCheck) else ()
  }

  private[commands] def groupGitSkills(
    skills: List[(Skill, SkillSourceMetadata)],
  ): Map[RepoBranchKey, List[(Skill, SkillSourceMetadata)]] = {
    skills.groupBy { case (_, meta) => RepoBranchKey(meta.repoUrl.fold("")(normalizeRepoUrl), meta.branch) }
  }

  private[commands] def resolveUpdateSource(
    request: CloneRequest,
    labels: List[String],
    clone: CloneRequest => Either[CloneError, CloneSuccess],
    askSwitch: (RepoUrl, GitBranch, List[String]) => SwitchBranchChoice,
  ): Either[UpdateSourceError, ResolvedUpdateSource] = {
    clone(request) match {
      case Right(cloned) => ResolvedUpdateSource(cloned, request.branch).asRight
      case Left(error @ (CloneError.Failed(_) | CloneError.InvalidBranch(_, _))) =>
        UpdateSourceError.CloneFailed(error).asLeft
      case Left(CloneError.MissingBranch(branch, strategy)) =>
        val choice = request.interactivity match {
          case Interactivity.NotAllowed => SwitchBranchChoice.KeepBranch
          case Interactivity.Allowed => askSwitch(request.repoUrl, branch, labels)
        }
        choice match {
          case SwitchBranchChoice.KeepBranch => UpdateSourceError.BranchRetained(branch).asLeft
          case SwitchBranchChoice.UseDefaultBranch =>
            val fallback = request.copy(
              targetPath = request.targetPath / os.up / "default-repo",
              branch = none[GitBranch],
              preferred = strategy.method.some,
              texts = GitClone.CloneTexts(
                s"Cloning ${request.repoUrl.value} (default branch)...",
                s"Cloned: ${request.repoUrl.value} (default branch)",
                s"Clone failed: ${request.repoUrl.value} (default branch)"
              ),
            )
            clone(fallback)
              .left
              .map(UpdateSourceError.CloneFailed(_))
              .map(cloned => ResolvedUpdateSource(cloned, none[GitBranch]))
        }
    }
  }

  private def askSwitchToDefaultBranch(
    repoUrl: RepoUrl,
    branch: GitBranch,
    labels: List[String]
  ): SwitchBranchChoice = {
    println(s"Repository: ${repoUrl.value}")
    labels.foreach(label => println(s"  $label"))
    val keep   = "Keep branch - skip these updates"
    val switch = "Switch to default branch"
    aiskills.cli.SigintHandler.install()
    Prompts.sync.use { prompts =>
      prompts.singleChoice(
        s"Branch '${branch.value}' no longer exists. Switch these installations to the repository's default branch for this and future updates?",
        List(keep, switch),
      ) match {
        case Completion.Finished(selected) =>
          if (selected === switch) SwitchBranchChoice.UseDefaultBranch else SwitchBranchChoice.KeepBranch
        case Completion.Fail(CompletionError.Interrupted) =>
          println("Cancelled - keeping the recorded branch".yellow)
          SwitchBranchChoice.KeepBranch
        case Completion.Fail(CompletionError.Error(_)) => SwitchBranchChoice.KeepBranch
      }
    }
  }

  private def failureDetail(ex: Throwable): String = Option(ex.getMessage).getOrElse(ex.toString)

  private[commands] def replaceGitUpdate(
    targetPath: os.Path,
    candidate: os.Path,
    backup: os.Path,
    move: (os.Path, os.Path) => Either[String, Unit],
  ): Either[GitUpdateError, Unit] = {
    move(targetPath, backup).left.map(GitUpdateError.ReplacementFailed(_)).flatMap { _ =>
      move(candidate, targetPath) match {
        case Right(_) => ().asRight
        case Left(detail) =>
          move(backup, targetPath) match {
            case Right(_) => GitUpdateError.ReplacementFailed(detail).asLeft
            case Left(rollbackDetail) =>
              GitUpdateError.RollbackFailed(backup, s"$detail. Rollback failed: $rollbackDetail").asLeft
          }
      }
    }
  }

  private[commands] def installGitUpdate(
    targetPath: os.Path,
    sourceDir: os.Path,
    metadata: SkillSourceMetadata,
  ): Either[GitUpdateError, Unit] = {
    val staging = Try(os.Path(java.nio.file.Files.createTempDirectory((targetPath / os.up).toNIO, ".aiskills-update-")))
      .toEither
      .left
      .map(ex => GitUpdateError.PreparationFailed(failureDetail(ex)))
    staging.flatMap { stage =>
      val candidate = stage / "candidate"
      val backup    = stage / "backup"
      val prepared  = Try {
        SkillFiles.copyWithoutGit(sourceDir, candidate, replaceExisting = false)
        reapplyRename(candidate, metadata)
        SkillMetadata.writeInstalledSkillMetadata(candidate, metadata)
      }.toEither.left.map(ex => GitUpdateError.PreparationFailed(failureDetail(ex)))
      val result    = prepared.flatMap { _ =>
        replaceGitUpdate(
          targetPath,
          candidate,
          backup,
          (from, to) => Try(os.move(from, to)).toEither.left.map(failureDetail)
        )
      }
      result match {
        case Left(GitUpdateError.RollbackFailed(_, _)) => ()
        case Left(GitUpdateError.PreparationFailed(_) | GitUpdateError.ReplacementFailed(_)) | Right(_) =>
          val _ = Try(os.remove.all(stage))
      }
      result
    }
  }

  /** Update installed skills from their recorded source metadata. An empty flagLocations means no scope flag was given. */
  def updateSkills(skillNames: List[String], mode: UpdateMode, flagLocations: Set[SkillLocation]): Unit = {
    val interactivity = if (GitClone.isStdinTty) Interactivity.Allowed else Interactivity.NotAllowed
    updateSkillsWith(skillNames, mode, flagLocations, interactivity, askLocalChange)
  }

  /** `updateSkills` with the terminal input and the local-change prompt given, so tests can replace them. */
  private[commands] def updateSkillsWith(
    skillNames: List[String],
    mode: UpdateMode,
    flagLocations: Set[SkillLocation],
    interactivity: Interactivity,
    askLocalChange: (Skill, SourceState) => LocalChangeChoice,
  ): Unit = {
    val requested = SkillNames.normalizeSkillNames(skillNames)
    val skills    = Skills.findAllSkills()

    if skills.isEmpty then {
      println("No skills installed.\n")
      println("Install skills:")
      println(s"  ${"aiskills install anthropics/skills".cyan}         ${"# Project (default)".dim}")
      println(s"  ${"aiskills install owner/skill --global".cyan}     ${"# Global (advanced)".dim}")
    } else {
      scopeTargets(skills, requested, flagLocations) match {
        case ScopeTargets(missing, targets) =>

          if missing.nonEmpty
          then println(s"Skipping missing skills: ${missing.mkString(", ")}".yellow)
          else ()

          if targets.isEmpty
          then println("No matching skills to update.".yellow)
          else {
            resolveScope(decideScope(targets, flagLocations, interactivity), "Updating") match {
              case Left(code) => sys.exit(code)
              case Right(locations) =>
                updateTargets(
                  targets.filter(s => locations.contains(s.location)),
                  mode,
                  interactivity,
                  askLocalChange,
                )
            }
          }
      }
    }
  }

  private def updateTargets(
    targets: List[Skill],
    mode: UpdateMode,
    interactivity: Interactivity,
    askLocalChange: (Skill, SourceState) => LocalChangeChoice,
  ): Unit = {
    // The answer "Keep all remaining" or "Overwrite all remaining" applies to the skills that come after it and
    // whose source changed or has an unknown version.
    val localChangeBulk = new java.util.concurrent.atomic.AtomicReference[LocalChangeBulk](LocalChangeBulk.Undecided)

    /** Turn `KeepLocalChanges` into `Replace` when the user chooses to overwrite. Other decisions stay. */
    def confirmLocalChanges(skill: Skill, decision: UpdateDecision): UpdateDecision = decision match {
      case UpdateDecision.KeepLocalChanges(source) =>
        val (action, nextBulk) =
          resolveLocalChange(source, localChangeBulk.get(), interactivity, () => askLocalChange(skill, source))
        localChangeBulk.set(nextBulk)
        action match {
          case LocalChangeAction.Overwrite => UpdateDecision.Replace
          case LocalChangeAction.Keep => decision
        }
      case UpdateDecision.Replace | UpdateDecision.UpToDate => decision
    }

    val missingMetadata       = List.newBuilder[String]
    val missingLocalSource    = List.newBuilder[String]
    val missingLocalSkillFile = List.newBuilder[String]
    val missingRepoUrl        = List.newBuilder[String]
    val missingRepoSkillFile  = List.newBuilder[(String, String)]
    val cloneFailures         = List.newBuilder[String]
    val retainedBranches      = List.newBuilder[String]
    val updateFailures        = List.newBuilder[String]
    val updatedSkills         = List.newBuilder[String]
    val upToDateSkills        = List.newBuilder[String]
    val localChangedSkills    = List.newBuilder[String]
    val versionUnknownSkills  = List.newBuilder[String]

    aiskills.cli.TempDirCleanup.ensureAtexitRegistered()

    // Phase 1: Classify targets by source type
    val classified = targets.map(skill => (skill, SkillMetadata.readSkillMetadata(skill.path)))

    val (noMeta, withMeta)       = classified.partition { case (_, meta) => meta.isEmpty }
    val withMetaFlat             = withMeta.collect { case (s, Some(m)) => (s, m) }
    val (localSkills, gitSkills) =
      withMetaFlat.partition { case (_, meta) => meta.sourceType === SkillSourceType.Local }
    val (gitWithUrl, gitNoUrl)   =
      gitSkills.partition { case (_, meta) => meta.repoUrl.isDefined }

    // Phase 2: Skip skills with no metadata or missing repo URL
    noMeta.foreach {
      case (skill, _) =>
        printResult(ResultStatus.Skipped, skill, "no source metadata; re-install once to enable updates".some)
        missingMetadata += skill.qualifiedName
    }

    gitNoUrl.foreach {
      case (skill, _) =>
        printResult(ResultStatus.Skipped, skill, "missing repo URL metadata".some)
        missingRepoUrl += skill.qualifiedName
    }

    // Phase 3: Process local skills individually
    localSkills.foreach {
      case (skill, meta) =>
        val localPath = meta.localPath.map(os.Path(_))
        localPath match {
          case None =>
            printResult(ResultStatus.Skipped, skill, "local source missing".some)
            missingLocalSource += skill.qualifiedName
          case Some(lp) if !os.exists(lp) =>
            printResult(ResultStatus.Skipped, skill, "local source missing".some)
            missingLocalSource += skill.qualifiedName
          case Some(lp) if !os.exists(lp / "SKILL.md") =>
            printResult(ResultStatus.Skipped, skill, "SKILL.md missing at local source".some)
            missingLocalSkillFile += skill.qualifiedName
          case Some(lp) =>
            val latest  = SkillHash.sourceDirectoryHash(lp).toOption
            val current = SkillHash.directoryHash(skill.path).toOption
            val local   = localState(meta.installedHash, current)
            confirmLocalChanges(skill, decideUpdate(mode, sourceState(meta.sourceHash, latest), local)) match {
              case UpdateDecision.Replace =>
                updateSkillFromDir(skill.path, lp)
                reapplyRename(skill.path, meta)
                val now         = aiskills.core.utils.isoNow()
                val updatedMeta = meta
                  .withSourceHash(latest)
                  .withInstalledAt(now)
                  .withCheckedAt(checkedAtFor(skill.location, now))
                SkillMetadata.writeInstalledSkillMetadata(skill.path, updatedMeta)
                printResult(ResultStatus.Updated, skill, updatedDetail(meta.sourceHash, latest, local).some)
                updatedSkills += skill.qualifiedName
                if latest.isEmpty then versionUnknownSkills += skill.qualifiedName else ()

              case UpdateDecision.UpToDate =>
                recordSkip(skill, meta, meta)
                printResult(ResultStatus.UpToDate, skill, none[String])
                upToDateSkills += skill.qualifiedName

              case UpdateDecision.KeepLocalChanges(source) =>
                recordSkip(skill, meta, meta)
                printResult(ResultStatus.LocalChanges, skill, localChangesDetail(source).some)
                localChangedSkills += skill.qualifiedName
            }
        }
    }

    // Phase 4: Clone each selected repository and branch group.
    if gitWithUrl.nonEmpty then {
      val groupedByRepo = groupGitSkills(gitWithUrl)

      val parentTempDir = aiskills.cli.TempDirCleanup.createTempDir()

      try {
        groupedByRepo.iterator.zipWithIndex.foreach {
          case ((_, groupSkills), idx) =>
            groupSkills.headOption.foreach {
              case (firstSkill, firstMeta) =>
                val cloneUrl    = firstMeta.repoUrl.getOrElse(RepoUrl(firstSkill.name))
                val repoSubDir  = parentTempDir / s"repo-$idx"
                os.makeDir.all(repoSubDir)
                val skillNames  = groupSkills.map { case (skill, _) => skill.qualifiedName }
                val skillsLabel = if skillNames.length > 1 then s" (${skillNames.length} skills)" else ""

                // A recorded auth method is a hint: it only moves that method to the front of the chain.
                val preferred = groupSkills.collectFirst {
                  case (_, meta) if meta.authMethod.isDefined => meta.authMethod
                }.flatten

                val branchLabel = firstMeta.branch.fold("default branch")(b => s"branch: ${b.value}")
                val request     = CloneRequest(
                  repoUrl = cloneUrl,
                  targetPath = repoSubDir / "repo",
                  branch = firstMeta.branch,
                  preferred = preferred,
                  interactivity = interactivity,
                  texts = GitClone.CloneTexts(
                    s"Cloning ${cloneUrl.value} ($branchLabel)$skillsLabel...",
                    s"Cloned: ${cloneUrl.value} ($branchLabel)$skillsLabel",
                    s"Clone failed: ${cloneUrl.value} ($branchLabel)",
                  ),
                )
                val labels      = groupSkills.map {
                  case (skill, _) =>
                    s"${skill.qualifiedName} (${skill.agent.toString}, ${skill.location.toString.toLowerCase}): ${skill.path}"
                }
                resolveUpdateSource(request, labels, GitClone.cloneRepoWithUi, askSwitchToDefaultBranch) match {
                  case Left(UpdateSourceError.BranchRetained(branch)) =>
                    groupSkills.foreach {
                      case (skill, _) =>
                        printResult(
                          ResultStatus.Skipped,
                          skill,
                          s"branch '${branch.value}' missing - selection retained".some,
                        )
                        retainedBranches += skill.qualifiedName
                    }
                  case Left(UpdateSourceError.CloneFailed(_)) =>
                    groupSkills.foreach {
                      case (skill, _) =>
                        printResult(ResultStatus.Skipped, skill, "git clone failed".some)
                        cloneFailures += skill.qualifiedName
                    }
                  case Right(resolved) =>
                    val repoDir        =
                      if (resolved.branch === request.branch) request.targetPath else repoSubDir / "default-repo"
                    val commit         = SkillHash.gitCommit(repoDir).toOption
                    val branchSwitched = resolved.branch =!= request.branch
                    groupSkills.foreach {
                      case (skill, meta) =>
                        val sourceDir = meta.subpath.fold(repoDir)(sp => repoDir / os.RelPath(sp))
                        if (!os.exists(sourceDir / "SKILL.md")) {
                          printResult(
                            ResultStatus.Skipped,
                            skill,
                            s"SKILL.md not found in repo at ${meta.subpath.getOrElse(".")}".some,
                          )
                          missingRepoSkillFile += skill.qualifiedName -> meta.subpath.getOrElse(".")
                        } else {
                          val latest    = SkillHash.sourceGitTreeHash(repoDir, meta.subpath).toOption
                          val current   = SkillHash.directoryHash(skill.path).toOption
                          // Without a branch switch, resolved.branch equals the recorded branch,
                          // because groups are keyed by branch.
                          val refreshed = meta
                            .withRepoUrl(resolved.cloned.url.some)
                            .withAuthMethod(resolved.cloned.method.some)
                            .withBranch(resolved.branch)
                          val local     = localState(meta.installedHash, current)
                          confirmLocalChanges(
                            skill,
                            decideUpdate(mode, sourceState(meta.sourceHash, latest), local),
                          ) match {
                            case UpdateDecision.Replace =>
                              val now         = aiskills.core.utils.isoNow()
                              val updatedMeta = refreshed
                                .withCommit(commit)
                                .withSourceHash(latest)
                                .withInstalledAt(now)
                                .withCheckedAt(checkedAtFor(skill.location, now))
                              installGitUpdate(skill.path, sourceDir, updatedMeta) match {
                                case Right(_) =>
                                  printResult(
                                    ResultStatus.Updated,
                                    skill,
                                    updatedDetail(meta.sourceHash, latest, local).some,
                                  )
                                  updatedSkills += skill.qualifiedName
                                  if latest.isEmpty then versionUnknownSkills += skill.qualifiedName else ()
                                case Left(error) =>
                                  val detail = error match {
                                    case GitUpdateError.PreparationFailed(message) =>
                                      s"Preparation failed: $message"
                                    case GitUpdateError.ReplacementFailed(message) =>
                                      s"Replacement failed: $message"
                                    case GitUpdateError.RollbackFailed(backup, message) =>
                                      s"$message. Recover the installation from: $backup"
                                  }
                                  printResult(ResultStatus.Skipped, skill, detail.some)
                                  updateFailures += skill.qualifiedName
                              }

                            case UpdateDecision.UpToDate =>
                              if branchSwitched then {
                                recordSkip(skill, meta, refreshed.withCommit(commit))
                                printResult(ResultStatus.UpToDate, skill, "now tracking the default branch".some)
                              } else {
                                // The commit is left as recorded, so a project skill gets no diff each time
                                // upstream moves.
                                recordSkip(skill, meta, refreshed)
                                printResult(ResultStatus.UpToDate, skill, none[String])
                              }
                              upToDateSkills += skill.qualifiedName

                            case UpdateDecision.KeepLocalChanges(source) =>
                              recordSkip(skill, meta, refreshed)
                              val detail =
                                if branchSwitched
                                then s"${localChangesDetail(source)}, now tracking the default branch"
                                else localChangesDetail(source)
                              printResult(ResultStatus.LocalChanges, skill, detail.some)
                              localChangedSkills += skill.qualifiedName
                          }
                        }
                    }
                }
            }
        }
      } finally {
        aiskills.cli.TempDirCleanup.safeRemoveAll(parentTempDir)
        aiskills.cli.TempDirCleanup.unregister(parentTempDir)
      }
    } else ()

    // Phase 5: Summary
    val missingMetadataList       = missingMetadata.result()
    val missingLocalSourceList    = missingLocalSource.result()
    val missingLocalSkillFileList = missingLocalSkillFile.result()
    val missingRepoUrlList        = missingRepoUrl.result()
    val missingRepoSkillFileList  = missingRepoSkillFile.result()
    val cloneFailuresList         = cloneFailures.result()
    val retainedBranchesList      = retainedBranches.result()
    val updateFailuresList        = updateFailures.result()
    val updatedList               = updatedSkills.result()
    val upToDateList              = upToDateSkills.result()
    val localChangedList          = localChangedSkills.result()
    val versionUnknownList        = versionUnknownSkills.result()

    val skipped =
      missingMetadataList.length +
        missingLocalSourceList.length +
        missingLocalSkillFileList.length +
        missingRepoUrlList.length +
        missingRepoSkillFileList.length +
        cloneFailuresList.length + retainedBranchesList.length + updateFailuresList.length

    println(
      s"Summary: ${updatedList.length} updated, ${upToDateList.length} up to date, ${localChangedList.length} local changes, $skipped skipped (${targets.length} total)".dim
    )

    if localChangedList.nonEmpty then {
      println(s"Local changes (${localChangedList.length}): ${localChangedList.mkString(", ")}".yellow)
      println(
        "Run `aiskills update --overwrite-local` to overwrite all local changes, or `aiskills update --overwrite-local <skill-name>` to overwrite some of them.".dim
      )
    } else ()

    if versionUnknownList.nonEmpty then {
      println(s"Versions not recorded (${versionUnknownList.length}): ${versionUnknownList.mkString(", ")}".yellow)
      println(
        "A version cannot be recorded without Git or when the source folder contains a symbolic link. These skills are updated on every run.".dim
      )
    } else ()

    if missingMetadataList.nonEmpty then {
      println(
        s"Missing source metadata (${missingMetadataList.length}): ${missingMetadataList.mkString(", ")}".yellow
      )
      println("Re-install these skills once to enable updates (e.g., `aiskills install <source>`).".dim)
    } else ()

    if missingLocalSourceList.nonEmpty then println(
      s"Local source missing (${missingLocalSourceList.length}): ${missingLocalSourceList.mkString(", ")}".yellow
    )
    else ()

    if missingLocalSkillFileList.nonEmpty then println(
      s"Local SKILL.md missing (${missingLocalSkillFileList.length}): ${missingLocalSkillFileList.mkString(", ")}".yellow
    )
    else ()

    if missingRepoUrlList.nonEmpty then println(
      s"Missing repo URL metadata (${missingRepoUrlList.length}): ${missingRepoUrlList.mkString(", ")}".yellow
    )
    else ()

    if missingRepoSkillFileList.nonEmpty then {
      val formatted = missingRepoSkillFileList.map { case (name, sub) => s"$name ($sub)" }.mkString(", ")
      println(s"Repo SKILL.md missing (${missingRepoSkillFileList.length}): $formatted".yellow)
    } else ()

    if (retainedBranchesList.nonEmpty) {
      println(
        s"Missing branch - selection retained (${retainedBranchesList.length}): ${retainedBranchesList.mkString(", ")}".yellow
      )
    } else { () }
    if (updateFailuresList.nonEmpty) {
      println(s"Update failed (${updateFailuresList.length}): ${updateFailuresList.mkString(", ")}".yellow)
    } else { () }

    if cloneFailuresList.nonEmpty then println(
      s"Clone failed (${cloneFailuresList.length}): ${cloneFailuresList.mkString(", ")}".yellow
    )
    else ()
  }

  private def updateSkillFromDir(targetPath: os.Path, sourceDir: os.Path): Unit = {
    val targetDir = targetPath / os.up
    os.makeDir.all(targetDir)

    if !isPathInside(targetPath, targetDir) then {
      System.err.println("Security error: Installation path outside target directory".red)
      sys.exit(1)
    } else {
      os.remove.all(targetPath)
      SkillFiles.copyWithoutGit(sourceDir, targetPath, replaceExisting = false)
    }
  }

  private def isPathInside(target: os.Path, parent: os.Path): Boolean =
    target.startsWith(parent)

  /** Re-apply the renamed name to SKILL.md after an update replaces it with the original source. */
  private def reapplyRename(skillPath: os.Path, meta: aiskills.core.SkillSourceMetadata): Unit =
    meta.name.foreach { renamedName =>
      val skillMdPath = skillPath / "SKILL.md"
      if os.exists(skillMdPath) then {
        val content = os.read(skillMdPath)
        val updated = Yaml.replaceYamlField(content, "name", renamedName)
        os.write.over(skillMdPath, updated)
      } else ()
    }

  /** Normalize a Git repository URL to a canonical form for grouping.
    * Strips protocol, trailing slashes, and .git suffix. Lowercases.
    * {{{
    * "https://github.com/owner/repo.git" -> "github.com/owner/repo"
    * "git@github.com:owner/repo.git"     -> "github.com/owner/repo"
    * }}}
    */
  def normalizeRepoUrl(url: RepoUrl): String = {
    val cleaned = url.value.trim.stripSuffix("/").stripSuffix(".git").toLowerCase
    if cleaned.startsWith("git@") then {
      val afterAt  = cleaned.stripPrefix("git@")
      val colonIdx = afterAt.indexOf(':')
      if colonIdx > 0 then {
        val host = afterAt.substring(0, colonIdx)
        val path = afterAt.substring(colonIdx + 1)
        s"$host/$path"
      } else cleaned
    } else if cleaned.startsWith("https://") then cleaned.stripPrefix("https://")
    else if cleaned.startsWith("http://") then cleaned.stripPrefix("http://")
    else if cleaned.startsWith("git://") then cleaned.stripPrefix("git://")
    else cleaned
  }
}
