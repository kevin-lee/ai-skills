package aiskills.cli.commands

import aiskills.cli.CliDefaults
import aiskills.core.{*, given}
import aiskills.core.utils.{AgentsMd, Dirs, SkillMdFinder, SkillMetadata, Skills}
import cats.*
import cats.derived.*
import cats.syntax.all.*
import cue4s.*
import extras.scala.io.syntax.color.*
import GitClone.{CloneError, CloneRequest, CloneSuccess, Interactivity}

/** Remove installed skills whose source no longer has them. Only skills with `.aiskills.json` are checked. */
object Cleanup {

  /** Ask: the user selects and confirms the skills to remove. AssumeYes (`--yes`): remove all without a prompt. */
  enum Confirmation derives Eq, Show {
    case Ask, AssumeYes
  }

  /** The parsed options of `aiskills cleanup`. An empty `locations` means no scope flag was given. */
  final case class CleanupOptions(confirmation: Confirmation, locations: Set[SkillLocation]) derives Eq, Show

  /** Why `cleanup` could not tell whether the source still has a skill. */
  enum NotCheckedReason derives Eq, Show {
    case MissingRepoUrl
    case MissingLocalPath
    case LocalSourceMissing(path: String)
    case CloneFailed
    case BranchMissing(branch: GitBranch)
  }

  enum SourceCheck derives Eq, Show {

    /** The source still has the skill. */
    case Present

    /** The source no longer has the skill. `where` is the subpath in the repository or the local folder. */
    case Gone(where: String)

    /** The recorded subpath has no SKILL.md, but a skill folder with the same name is at `subpath`. */
    case Moved(subpath: String)

    case NotChecked(reason: NotCheckedReason)
  }

  final case class CheckedSkill(skill: Skill, check: SourceCheck) derives Eq, Show

  /** A local source is gone only when its folder exists without SKILL.md. A missing folder can be a drive that is not
    * mounted, so it is not checked.
    */
  private[commands] def checkLocalSource(meta: SkillSourceMetadata): SourceCheck =
    meta.localPath match {
      case None => SourceCheck.NotChecked(NotCheckedReason.MissingLocalPath)
      case Some(path) =>
        val folder = os.Path(path)
        if !os.exists(folder) then SourceCheck.NotChecked(NotCheckedReason.LocalSourceMissing(path))
        else if os.exists(folder / "SKILL.md") then SourceCheck.Present
        else SourceCheck.Gone(path)
    }

  /** Check a cloned repository. When `<subpath>/SKILL.md` is missing, a SKILL.md in a folder with the same name at
    * another path means that the skill moved. A repo-root skill has no folder name to look for.
    */
  private[commands] def checkRepoSource(repoDir: os.Path, subpath: Option[String]): SourceCheck = {
    val skillDir = subpath.fold(repoDir)(sp => repoDir / os.RelPath(sp))
    if os.exists(skillDir / "SKILL.md") then SourceCheck.Present
    else
      subpath.map(sp => os.RelPath(sp).last) match {
        case None => SourceCheck.Gone(".")
        case Some(name) =>
          SkillMdFinder
            .listSkillMds(repoDir)
            .map(_ / os.up)
            .filter(dir => dir =!= repoDir && dir.last === name)
            .map(_.relativeTo(repoDir).toString)
            .sorted
            .headOption
            .fold(SourceCheck.Gone(subpath.getOrElse(".")))(SourceCheck.Moved(_))
      }
  }

  /** Check the source of each skill. Each repository and branch is cloned once. A missing branch is not switched. */
  private[commands] def checkSources(
    managed: List[(Skill, SkillSourceMetadata)],
    interactivity: Interactivity,
    clone: CloneRequest => Either[CloneError, CloneSuccess],
  ): List[CheckedSkill] = {
    val (localSkills, gitSkills) = managed.partition { case (_, meta) => meta.sourceType === SkillSourceType.Local }
    val (gitWithUrl, gitNoUrl)   = gitSkills.partition { case (_, meta) => meta.repoUrl.isDefined }

    val localChecked = localSkills.map { case (skill, meta) => CheckedSkill(skill, checkLocalSource(meta)) }
    val noUrlChecked = gitNoUrl.map {
      case (skill, _) => CheckedSkill(skill, SourceCheck.NotChecked(NotCheckedReason.MissingRepoUrl))
    }

    val gitChecked =
      if gitWithUrl.isEmpty then Nil
      else {
        aiskills.cli.TempDirCleanup.ensureAtexitRegistered()
        val parentTempDir = aiskills.cli.TempDirCleanup.createTempDir()
        try {
          Update.groupGitSkills(gitWithUrl).toList.zipWithIndex.flatMap {
            case ((_, groupSkills), idx) =>
              checkRepoGroup(groupSkills, parentTempDir / s"repo-$idx", interactivity, clone)
          }
        } finally {
          aiskills.cli.TempDirCleanup.safeRemoveAll(parentTempDir)
          aiskills.cli.TempDirCleanup.unregister(parentTempDir)
        }
      }

    localChecked ++ noUrlChecked ++ gitChecked
  }

  private def checkRepoGroup(
    groupSkills: List[(Skill, SkillSourceMetadata)],
    repoSubDir: os.Path,
    interactivity: Interactivity,
    clone: CloneRequest => Either[CloneError, CloneSuccess],
  ): List[CheckedSkill] =
    groupSkills.headOption.toList.flatMap {
      case (_, firstMeta) =>
        os.makeDir.all(repoSubDir)
        val cloneUrl    = firstMeta.repoUrl.getOrElse(RepoUrl(""))
        val branchLabel = firstMeta.branch.fold("default branch")(b => s"branch: ${b.value}")
        val preferred   =
          groupSkills.collectFirst { case (_, meta) if meta.authMethod.isDefined => meta.authMethod }.flatten
        val request     = CloneRequest(
          repoUrl = cloneUrl,
          targetPath = repoSubDir / "repo",
          branch = firstMeta.branch,
          preferred = preferred,
          interactivity = interactivity,
          texts = GitClone.CloneTexts(
            s"Cloning ${cloneUrl.value} ($branchLabel)...",
            s"Cloned: ${cloneUrl.value} ($branchLabel)",
            s"Clone failed: ${cloneUrl.value} ($branchLabel)",
          ),
        )
        // A missing branch is never switched: cleanup only reads the source.
        Update.resolveUpdateSource(request, Nil, clone, (_, _, _) => Update.SwitchBranchChoice.KeepBranch) match {
          case Left(Update.UpdateSourceError.BranchRetained(branch)) =>
            groupSkills.map {
              case (skill, _) => CheckedSkill(skill, SourceCheck.NotChecked(NotCheckedReason.BranchMissing(branch)))
            }
          case Left(Update.UpdateSourceError.CloneFailed(_)) =>
            groupSkills.map {
              case (skill, _) => CheckedSkill(skill, SourceCheck.NotChecked(NotCheckedReason.CloneFailed))
            }
          case Right(_) =>
            groupSkills.map {
              case (skill, meta) => CheckedSkill(skill, checkRepoSource(request.targetPath, meta.subpath))
            }
        }
    }

  private def skillText(skill: Skill): String =
    s"${skill.qualifiedName} (${skill.location.toString.toLowerCase}, ${skill.agent.toString}): ${Dirs.displaySkillsDir(skill.agent, skill.location)}"

  private def notCheckedDetail(reason: NotCheckedReason): String = reason match {
    case NotCheckedReason.MissingRepoUrl => "missing repo URL metadata"
    case NotCheckedReason.MissingLocalPath => "missing local path metadata"
    case NotCheckedReason.LocalSourceMissing(path) => s"local source folder not found: $path"
    case NotCheckedReason.CloneFailed => "git clone failed"
    case NotCheckedReason.BranchMissing(branch) => s"branch '${branch.value}' not found"
  }

  private def printCheck(checked: CheckedSkill): Unit = checked.check match {
    case SourceCheck.Present => ()
    case SourceCheck.Gone(where) =>
      println(
        s"${"🟥 Orphaned:   ".red.bold} ${skillText(checked.skill).red} ${s"(SKILL.md not found in source at $where)".red.bold}"
      )
    case SourceCheck.Moved(subpath) =>
      println(
        s"${"🟨 Moved:      ".yellow.bold} ${skillText(checked.skill).yellow} ${s"(now at $subpath - re-install to track it)".yellow.bold}"
      )
    case SourceCheck.NotChecked(reason) =>
      println(s"${"⬜ Not checked:".bold} ${skillText(checked.skill)} ${s"(${notCheckedDetail(reason)})".bold}")
  }

  private def removeSkills(skills: List[Skill]): List[Skill] = {
    val (refused, removable) = skills.partitionMap(skill => Remove.mixedFolderError(skill).toLeft(skill))
    refused.foreach(message => System.err.println(s"Error: $message".red))
    removable.foreach { skill =>
      Remove.removeSkillFiles(skill)
      println(s"✅ Removed: ${skillText(skill)}".green)
    }
    removable.map(s => (s.agent, s.location)).distinct.foreach {
      case (agent, location) => AgentsMd.updateAgentsMdForAgent(agent, location)
    }
    removable
  }

  private def isMoved(check: SourceCheck): Boolean = check match {
    case SourceCheck.Moved(_) => true
    case SourceCheck.Present | SourceCheck.Gone(_) | SourceCheck.NotChecked(_) => false
  }

  private def isNotChecked(check: SourceCheck): Boolean = check match {
    case SourceCheck.NotChecked(_) => true
    case SourceCheck.Present | SourceCheck.Gone(_) | SourceCheck.Moved(_) => false
  }

  /** `--yes` never prompts, so without a scope flag it checks both scopes. */
  private[commands] def scopeInteractivity(confirmation: Confirmation, interactivity: Interactivity): Interactivity =
    confirmation match {
      case Confirmation.Ask => interactivity
      case Confirmation.AssumeYes => Interactivity.NotAllowed
    }

  /** Check the skills in scope and remove the orphaned ones. Returns the removed skills, or Left(exit code) when a
    * prompt is cancelled or fails. `choose` selects and confirms the skills to remove for Confirmation.Ask, and
    * returns Nil when the user does not confirm.
    */
  private[commands] def run(
    skills: List[Skill],
    confirmation: Confirmation,
    flagLocations: Set[SkillLocation],
    interactivity: Interactivity,
    clone: CloneRequest => Either[CloneError, CloneSuccess],
    choose: List[Skill] => Either[Int, List[Skill]],
  ): Either[Int, List[Skill]] = {
    val scoped = Update.scopeTargets(skills, Nil, flagLocations).targets
    if scoped.isEmpty then {
      println("No skills found in the selected scope.".yellow)
      List.empty[Skill].asRight[Int]
    } else {
      Update
        .resolveScope(
          Update.decideScope(scoped, flagLocations, scopeInteractivity(confirmation, interactivity)),
          "Cleaning up",
        )
        .flatMap { locations =>
          val inScope    = scoped.filter(s => locations.contains(s.location))
          val withMeta   = inScope.map(skill => (skill, SkillMetadata.readSkillMetadata(skill.path)))
          val managed    = withMeta.collect { case (skill, Some(meta)) => (skill, meta) }
          val checked    = checkSources(managed, interactivity, clone)
          checked.foreach(printCheck)
          val orphaned   = checked.collect { case CheckedSkill(skill, SourceCheck.Gone(_)) => skill }
          val moved      = checked.count(c => isMoved(c.check))
          val notChecked = checked.count(c => isNotChecked(c.check))
          val present    = checked.length - orphaned.length - moved - notChecked
          println(
            s"Summary: ${orphaned.length} orphaned, $moved moved, $notChecked not checked, $present in source, ${withMeta.length - managed.length} not installed by aiskills (${inScope.length} total)".dim
          )

          if orphaned.isEmpty then {
            println("No orphaned skills found.".green)
            List.empty[Skill].asRight[Int]
          } else
            (confirmation, interactivity) match {
              case (Confirmation.AssumeYes, _) =>
                removeSkills(orphaned).asRight[Int]
              case (Confirmation.Ask, Interactivity.Allowed) =>
                choose(orphaned).map { selected =>
                  if selected.isEmpty then {
                    println("Cancelled.".yellow)
                    List.empty[Skill]
                  } else removeSkills(selected)
                }
              case (Confirmation.Ask, Interactivity.NotAllowed) =>
                println("Nothing was removed. Run `aiskills cleanup --yes` to remove the orphaned skills.".yellow)
                List.empty[Skill].asRight[Int]
            }
        }
    }
  }

  /** Let the user select the orphaned skills to remove (all selected), then confirm. Right(Nil) when not confirmed. */
  private def selectAndConfirm(orphaned: List[Skill]): Either[Int, List[Skill]] = {
    val labels = orphaned.map(skillText)
    aiskills.cli.SigintHandler.install()
    Prompts.sync.use { prompts =>
      prompts.run(CliDefaults.mandatoryMultiChoiceAllSelected("Select orphaned skills to remove", labels)) match {
        case Completion.Finished(selectedLabels) =>
          val selected = orphaned.zip(labels).collect { case (skill, label) if selectedLabels.contains(label) => skill }
          Remove.confirmRemoval(selected).map(confirmed => if confirmed then selected else List.empty[Skill])
        case Completion.Fail(CompletionError.Interrupted) =>
          println("\n\nCancelled by user".yellow)
          0.asLeft
        case Completion.Fail(CompletionError.Error(msg)) =>
          System.err.println(s"Error: $msg")
          1.asLeft
      }
    }
  }

  /** The entry point of `aiskills cleanup`. An empty flagLocations means no scope flag was given. */
  def cleanupSkills(confirmation: Confirmation, flagLocations: Set[SkillLocation]): Unit = {
    val skills = Skills.findAllSkills()
    if skills.isEmpty then println("No skills installed.")
    else {
      val interactivity = if GitClone.isStdinTty then Interactivity.Allowed else Interactivity.NotAllowed
      run(skills, confirmation, flagLocations, interactivity, GitClone.cloneRepoWithUi, selectAndConfirm) match {
        case Left(code) => sys.exit(code)
        case Right(removed) =>
          if removed.nonEmpty then println(s"\n✅ Removed ${removed.length} skill(s)".green) else ()
      }
    }
  }
}
