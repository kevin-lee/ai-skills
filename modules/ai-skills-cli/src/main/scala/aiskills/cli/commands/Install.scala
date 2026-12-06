package aiskills.cli.commands

import OverwritePrompt.{BulkDecision, OverwriteChoice}
import aiskills.cli.CliDefaults
import aiskills.core.utils.{
  AgentsMd,
  Dirs,
  MarketplaceSkills,
  SkillFiles,
  SkillGroups,
  SkillHash,
  SkillMdFinder,
  SkillMetadata,
  Skills,
  Yaml
}
import aiskills.core.{*, given}
import cats.syntax.all.*
import cue4s.*
import extras.scala.io.syntax.color.*

object Install {

  /** Check if the source is a local path. */
  def isLocalPath(source: String): Boolean =
    source.startsWith("/") ||
      source.startsWith("./") ||
      source.startsWith("../") ||
      source.startsWith("~/") ||
      source.startsWith("$HOME/")

  /** Check if the source is a git URL (SSH, git://, or HTTPS). */
  def isGitUrl(source: String): Boolean =
    source.startsWith("git@") ||
      source.startsWith("git://") ||
      source.startsWith("http://") ||
      source.startsWith("https://") ||
      source.endsWith(".git")

  /** Extract the repo name from the git URL. */
  def getRepoName(repoUrl: RepoUrl): Option[String] = {
    val cleaned = repoUrl.value.stripSuffix(".git")
    cleaned.split("/").lastOption.flatMap { lastPart =>
      val maybeRepo = if lastPart.contains(":") then lastPart.split(":").lastOption else lastPart.some
      maybeRepo.filter(_.nonEmpty)
    }
  }

  /** Expand ~ to home directory. */
  def expandPath(source: String): os.Path =
    if source.startsWith("~/") || source.startsWith("$HOME/") then os.home / os.RelPath(source.drop(2))
    else
      os.Path(source, os.pwd)

  /** Ensure target path stays within target directory. */
  def isPathInside(targetPath: os.Path, targetDir: os.Path): Boolean =
    targetPath.startsWith(targetDir)

  /** Get directory size in bytes, leaving out `.git`, which is not copied. */
  def getDirectorySize(dirPath: os.Path): Long =
    if !os.exists(dirPath) then 0L
    else
      os.walk(dirPath, skip = _.last === ".git")
        .filter(os.isFile(_))
        .map(p => os.stat(p).size)
        .sum

  /** Format bytes to human-readable size. */
  def formatSize(bytes: Long): String =
    if bytes < 1024 then s"${bytes}B"
    else if bytes < 1024 * 1024 then f"${bytes / 1024.0}%.1fKB"
    else f"${bytes / (1024.0 * 1024.0)}%.1fMB"

  /** Empty or whitespace-only subpath renders as `<root>` to distinguish root-level skills. */
  private def subpathOrRoot(subpath: String): String =
    if subpath.trim.isEmpty then "<root>" else subpath

  /** Format a skill label with name, subpath, and size for display in selection lists.
    * Empty or whitespace-only subpath renders as `<root>` to distinguish root-level skills.
    */
  def skillLabel(skillName: String, subpath: String, size: Long): String =
    s"${skillName.padTo(25, ' ')} (${subpathOrRoot(subpath)})".padTo(60, ' ') + s" ${formatSize(size)}"

  /** Format a skill name with its subpath for display in messages.
    * Empty or whitespace-only subpath renders as `<root>` to distinguish root-level skills.
    */
  def skillNameWithSubpath(skillName: String, subpath: String): String =
    s"$skillName (${subpathOrRoot(subpath)})"

  /** Read the subpath of an already-installed skill from its metadata. */
  def existingSubpathLabel(targetPath: os.Path): String =
    SkillMetadata.readSkillMetadata(targetPath).flatMap(_.subpath).getOrElse("")

  /** Select items from a list by matching their labels against selected labels. */
  def selectByLabel[A](labels: List[String], items: List[A], selectedLabels: List[String]): List[A] =
    selectedLabels
      .flatMap { label =>
        labels.zipWithIndex.find { case (l, _) => l === label }.map { case (_, idx) => idx }
      }
      .map(items(_))

  /** Resolve agents and location from options, prompting interactively when not specified. */
  private def resolveAgentsAndLocation(options: InstallOptions): (List[Agent], Set[SkillLocation]) = {
    options.agent match {
      case Some(agents) => (agents, options.locations)
      case None =>
        val agents    = promptForAgents()
        val locations =
          if options.locations.nonEmpty then options.locations
          else if os.pwd === os.home then Set(SkillLocation.Global)
          else promptForLocation(agents)
        (agents, locations)
    }
  }

  private def promptForAgents(): List[Agent] = {
    val agentLabels = Agent.all.map(InteractiveHelper.targetAgentLabel)

    aiskills.cli.SigintHandler.install()
    val result = Prompts.sync.use { prompts =>
      prompts.run(CliDefaults.mandatoryMultiChoiceNoneSelected("Select target agent(s)", agentLabels)) match {
        case Completion.Finished(selectedLabels) =>
          InteractiveHelper.selectAgentsByLabels(Agent.all, selectedLabels).asRight
        case Completion.Fail(CompletionError.Interrupted) =>
          println("\n\nCancelled by user".yellow)
          0.asLeft
        case Completion.Fail(CompletionError.Error(msg)) =>
          System.err.println(s"Error: $msg")
          1.asLeft
      }
    }
    result match {
      case Left(code) => throw SkillInstallException(code) // scalafix:ok DisableSyntax.throw
      case Right(agents) => agents
    }
  }

  private def promptForLocation(agents: List[Agent]): Set[SkillLocation] = {
    val projectPaths   = agents.map(_.projectDirName).distinct.mkString(", ")
    val globalPaths    = agents.map(a => Dirs.displayGlobalBaseResolved(a)).distinct.mkString(", ")
    val locationLabels = List(
      s"global  ($globalPaths)",
      s"project ($projectPaths)",
      "both",
    )

    aiskills.cli.SigintHandler.install()
    val result = Prompts.sync.use { prompts =>
      prompts.singleChoice("Select install location", locationLabels) match {
        case Completion.Finished(selected) =>
          if selected.startsWith("project") then Set(SkillLocation.Project).asRight
          else if selected.startsWith("global") then Set(SkillLocation.Global).asRight
          else Set(SkillLocation.Global, SkillLocation.Project).asRight
        case Completion.Fail(CompletionError.Interrupted) =>
          println("\n\nCancelled by user".yellow)
          0.asLeft
        case Completion.Fail(CompletionError.Error(msg)) =>
          System.err.println(s"Error: $msg")
          1.asLeft
      }
    }
    result match {
      case Left(code) => throw SkillInstallException(code) // scalafix:ok DisableSyntax.throw
      case Right(locations) => locations
    }
  }

  private[commands] def validateBranchForSource(source: String, branch: Option[GitBranch]): Either[String, Unit] = {
    branch.fold(().asRight[String]) { selected =>
      if (isLocalPath(source)) {
        "--branch is only supported for Git sources, not local directories".asLeft
      } else {
        GitClone.validateBranch(selected)
      }
    }
  }

  /** Install skill from local path, GitHub, or Git URL. */
  def installSkill(source: String, options: InstallOptions): Unit = {
    validateBranchForSource(source, options.branch) match {
      case Left(detail) =>
        System.err.println(s"Error: $detail".red)
        throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
      case Right(_) => ()
    }
    aiskills.cli.TempDirCleanup.ensureAtexitRegistered()

    // Resolve agents and location (interactive if not specified) before cloning
    val (agents, locations) = resolveAgentsAndLocation(options)

    // Resolve source once
    val resolvedSource = resolveSource(
      source,
      branch = options.branch,
      interactivity =
        if options.yes then GitClone.Interactivity.NotAllowed else GitClone.Interactivity.Allowed,
    )

    try {
      val deduped = Dirs.dedupeAgentLocationTargets(agents, locations.toList)
      InteractiveHelper.printSkippedTargets(deduped.skipped)

      for {
        (agent, location) <- deduped.kept
      } do {
        val isProject = location === SkillLocation.Project
        val targetDir = Dirs.getSkillsDir(agent, location)
        val layout    = Agent.groupLayout(agent)

        val locationDisplay =
          if isProject then s"project (${Dirs.displaySkillsDir(agent, location)})".blue
          else s"global (${Dirs.displaySkillsDir(agent, location)})".dim

        if agents.length > 1 || locations.size > 1
        then println(s"\n--- ${agent.toString} (${location.toString.toLowerCase}) ---".bold)
        else ()

        val branchLabel = options.branch.fold("")(b => s" (branch: ${b.value})")
        println(s"Installing from: ${source.cyan}$branchLabel")
        println(s"Location: $locationDisplay")
        InteractiveHelper.sharedDirNote(agent, location).foreach(note => println(note.yellow))
        if agents.length <= 1 && locations.size <= 1 then {
          if !isProject && os.pwd =!= os.home then println(
            s"Global install selected (${Dirs.displaySkillsDir(agent, SkillLocation.Global)}). Omit --global for ./${Dirs.displaySkillsDir(agent, SkillLocation.Project)}.".dim
          )
          else ()
        } else ()
        println()

        resolvedSource match {
          case ResolvedSource.Local(localPath, sourceInfo) =>
            installFromLocal(localPath, targetDir, layout, isProject, options, sourceInfo)

          case ResolvedSource.Git(repoDir, repoUrl, skillSubpath, sourceInfo) =>
            if skillSubpath.nonEmpty then installSpecificSkill(
              repoDir,
              skillSubpath,
              targetDir,
              layout,
              isProject,
              options,
              sourceInfo
            )
            else {
              val repoName = getRepoName(repoUrl)
              installFromRepo(repoDir, targetDir, layout, isProject, options, repoName, sourceInfo)
            }
        }

        AgentsMd.updateAgentsMdForAgent(agent, location)
      }

      printCodexDuplicateWarning(deduped.kept)
      printPostInstallHints(locations)
    } finally {
      resolvedSource.cleanup()
    }
  }

  final class SkillInstallException(val exitCode: Int) extends RuntimeException

  /** Resolved source — either local or a cloned git repo. */
  private enum ResolvedSource {
    case Local(localPath: os.Path, sourceInfo: InstallSourceInfo)
    case Git(repoDir: os.Path, repoUrl: RepoUrl, skillSubpath: String, sourceInfo: InstallSourceInfo)
  }

  private object ResolvedSource {
    extension (rs: ResolvedSource) {
      def cleanup(): Unit = rs match {
        case ResolvedSource.Git(repoDir, _, _, _) =>
          val tempDir = repoDir / os.up
          aiskills.cli.TempDirCleanup.safeRemoveAll(tempDir)
          aiskills.cli.TempDirCleanup.unregister(tempDir)
        case ResolvedSource.Local(_, _) => ()
      }
    }
  }

  /** Parse a non-local source into (repoUrl, skillSubpath). */
  private def parseGitSource(source: String): (RepoUrl, String) = {
    if isGitUrl(source) then (RepoUrl(source), "")
    else {
      val parts = source.split("/").toList
      parts match {
        case owner :: repo :: Nil =>
          (RepoUrl(s"https://github.com/$owner/$repo"), "")
        case owner :: repo :: rest =>
          (RepoUrl(s"https://github.com/$owner/$repo"), rest.mkString("/"))
        case _ =>
          System.err.println("Error: Invalid source format".red)
          System.err.println("Expected: owner/repo, owner/repo/skill-name, git URL, or local path")
          throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
      }
    }
  }

  /** Resolve source into either a local path or a cloned git repo. */
  private def resolveSource(
    source: String,
    branch: Option[GitBranch],
    interactivity: GitClone.Interactivity
  ): ResolvedSource = {
    if isLocalPath(source) then {
      val localPath  = expandPath(source)
      val sourceInfo = InstallSourceInfo(
        source = source,
        sourceType = SkillSourceType.Local,
        repoUrl = none[RepoUrl],
        branch = none[GitBranch],
        authMethod = none[GitAuthMethod],
        commit = none[GitCommitHash],
        localRoot = localPath.some,
      )
      ResolvedSource.Local(localPath, sourceInfo)
    } else {
      val (repoUrl, skillSubpath) = parseGitSource(source)

      val tempDir = aiskills.cli.TempDirCleanup.createTempDir()

      val cloned =
        GitClone.cloneRepoWithUi(
          GitClone.CloneRequest(
            repoUrl,
            tempDir / "repo",
            branch = branch,
            preferred = none[GitAuthMethod],
            interactivity = interactivity,
            texts = GitClone.CloneTexts(
              branch.fold("Cloning repository...")(b => s"Cloning repository (branch: ${b.value})..."),
              "Repository cloned",
              "Clone failed"
            ),
          )
        ) match {
          case Left(_) =>
            aiskills.cli.TempDirCleanup.safeRemoveAll(tempDir)
            aiskills.cli.TempDirCleanup.unregister(tempDir)
            throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
          case Right(success) => success
        }

      val sourceInfo = InstallSourceInfo(
        source = source,
        sourceType = SkillSourceType.Git,
        repoUrl = cloned.url.some,
        branch = branch,
        authMethod = cloned.method.some,
        commit = SkillHash.gitCommit(tempDir / "repo").toOption,
        localRoot = none[os.Path],
      )

      ResolvedSource.Git(tempDir / "repo", cloned.url, skillSubpath, sourceInfo)
    }
  }

  /** Display an installed skill path, annotated with the env var it came from (if any). */
  private def displayInstallLocation(path: os.Path): String =
    Dirs.displayPath(path) + Dirs.envVarAnnotationFor(path).fold("")(varName => s" (from $$$varName)")

  /** Codex reads both its own skills folder and the Universal folder. A grouped skill in both is listed twice by
    * Codex: as `<group>:<skill>` from `.codex/skills` and as `<skill>` from `.agents/skills`.
    */
  private def printCodexDuplicateWarning(targets: List[(Agent, SkillLocation)]): Unit =
    targets
      .collect { case (Agent.Codex, location) => location }
      .filter(location => targets.contains((Agent.Universal, location)))
      .foreach { location =>
        val duplicates = SkillGroups.codexDuplicates(
          Skills.findSkillsByAgent(Agent.Codex, location),
          Skills.findSkillsByAgent(Agent.Universal, location),
        )
        if duplicates.nonEmpty then {
          val names = duplicates.map(_.qualifiedName).distinct.sorted.mkString(", ")
          System
            .err
            .println(
              s"\n\u26a0\ufe0f  Warning: Codex reads both .codex/skills and .agents/skills (${location.toString.toLowerCase}). It can list these skills twice, as group:skill and as skill: $names".yellow
            )
          System.err.println("   Install grouped skills for Codex or for Universal, not both, to avoid this.".dim)
        } else ()
      }

  private def printPostInstallHints(locations: Set[SkillLocation]): Unit = {
    println(s"\n${"Read skill:".dim} ${"aiskills read <skill-name>".cyan}")
    if locations.contains(SkillLocation.Project) then println(
      s"${"Sync to other agents:".dim} ${"aiskills sync <skill-name> --from <agent> --to <agent>".cyan}"
    )
    else ()
  }

  private def installFromLocal(
    localPath: os.Path,
    targetDir: os.Path,
    layout: SkillLayout,
    isProject: Boolean,
    options: InstallOptions,
    sourceInfo: InstallSourceInfo,
  ): Unit = {
    if !os.exists(localPath) then {
      System.err.println(s"Error: Path does not exist: $localPath".red)
      throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
    } else if !os.isDir(localPath) then {
      System.err.println("Error: Path must be a directory".red)
      throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
    } else {
      val skillMdPath = localPath / "SKILL.md"
      if os.exists(skillMdPath) then installSingleLocalSkill(localPath, targetDir, isProject, options, sourceInfo)
      else installFromRepo(localPath, targetDir, layout, isProject, options, none[String], sourceInfo)
    }
  }

  private def installSingleLocalSkill(
    skillDir: os.Path,
    targetDir: os.Path,
    isProject: Boolean,
    options: InstallOptions,
    sourceInfo: InstallSourceInfo,
  ): Unit = {
    val skillMdPath = skillDir / "SKILL.md"
    val content     = os.read(skillMdPath)

    if !Yaml.hasValidFrontmatter(content) then {
      System.err.println("Error: Invalid SKILL.md (missing YAML frontmatter)".red)
      throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
    } else {
      val skillName  = skillDir.last
      val targetPath = targetDir / skillName
      val metadata   = buildLocalMetadata(sourceInfo, skillDir, localSourceHash(skillDir))

      SkillGroups.folderClash(targetDir, SkillLayout.Flat, none[GroupName], skillName) match {
        case Some(clash) =>
          System.err.println(s"Error: ${SkillGroups.renderFolderClash(clash)}".red)
        case None =>
          resolveConflict(
            skillName,
            targetPath,
            targetDir,
            s"$skillName-copy",
            SkillGroups.foreignSkill(targetPath, none[GroupName], metadata.some),
            isProject,
            options.yes,
          ) match {
            case ConflictResolution.Skip =>
              println(s"Skipped: $skillName".yellow)

            case ConflictResolution.Overwrite | ConflictResolution.NoConflict =>
              os.makeDir.all(targetDir)
              if !isPathInside(targetPath, targetDir) then {
                System.err.println("Security error: Installation path outside target directory".red)
                throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
              } else {
                SkillFiles.copyWithoutGit(skillDir, targetPath, replaceExisting = true)
                SkillMetadata.writeInstalledSkillMetadata(targetPath, metadata)

                println(s"\u2705 Installed: $skillName".green)
                println(s"   Location: ${displayInstallLocation(targetPath)}")
              }

            case ConflictResolution.Rename(newName) =>
              installSkillWithRename(skillDir, targetDir, newName, metadata)
              println(s"\u2705 Installed: $skillName as $newName".green)
              println(s"   Location: ${displayInstallLocation(targetDir / newName)}")
          }
      }
    }
  }

  private def installSpecificSkill(
    repoDir: os.Path,
    skillSubpath: String,
    targetDir: os.Path,
    layout: SkillLayout,
    isProject: Boolean,
    options: InstallOptions,
    sourceInfo: InstallSourceInfo,
  ): Unit = {
    val skillDir    = repoDir / os.RelPath(skillSubpath)
    val skillMdPath = skillDir / "SKILL.md"

    if !os.exists(skillMdPath) then {
      System.err.println(s"Error: SKILL.md not found at $skillSubpath".red)
      throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
    } else {
      val content = os.read(skillMdPath)
      if !Yaml.hasValidFrontmatter(content) then {
        System.err.println("Error: Invalid SKILL.md (missing YAML frontmatter)".red)
        throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
      } else {
        val skillName    = skillSubpath.split("/").last
        val sourceGroups = SkillGroups.detectSourceGroups(repoDir, List(skillDir))
        printGroupWarnings(sourceGroups.warnings)
        val group        = sourceGroups.byDir.get(skillDir)
        val displayName  = SkillGroups.qualifiedName(group, skillName)
        val targetPath   = SkillGroups.skillPath(targetDir, layout, group, skillName)
        val metadata     =
          buildGitMetadata(sourceInfo, skillSubpath, gitSourceHash(repoDir, skillSubpath)).withGroup(group)

        SkillGroups.folderClash(targetDir, layout, group, skillName) match {
          case Some(clash) =>
            System.err.println(s"Error: ${SkillGroups.renderFolderClash(clash)}".red)
          case None =>
            resolveConflict(
              displayName,
              targetPath,
              targetPath / os.up,
              renameSuggestion(layout, group, skillName),
              SkillGroups.foreignSkill(targetPath, group, metadata.some),
              isProject,
              options.yes,
            ) match {
              case ConflictResolution.Skip =>
                println(s"Skipped: $displayName".yellow)

              case ConflictResolution.Overwrite | ConflictResolution.NoConflict =>
                os.makeDir.all(targetDir)
                if !isPathInside(targetPath, targetDir) then {
                  System.err.println("Security error: Installation path outside target directory".red)
                  throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
                } else {
                  ensureGroupFolder(targetDir, layout, group)
                  SkillFiles.copyWithoutGit(skillDir, targetPath, replaceExisting = true)
                  SkillMetadata.writeInstalledSkillMetadata(targetPath, metadata)

                  println(s"\u2705 Installed: $displayName".green)
                  println(s"   Location: ${displayInstallLocation(targetPath)}")
                }

              case ConflictResolution.Rename(newName) =>
                installSkillWithRename(skillDir, targetPath / os.up, newName, metadata)
                println(s"\u2705 Installed: $displayName as $newName".green)
                println(s"   Location: ${displayInstallLocation(targetPath / os.up / newName)}")
            }
        }
      }
    }
  }

  private def installFromRepo(
    repoDir: os.Path,
    targetDir: os.Path,
    layout: SkillLayout,
    isProject: Boolean,
    options: InstallOptions,
    repoName: Option[String],
    sourceInfo: InstallSourceInfo,
  ): Unit = {
    val rootSkillPath = repoDir / "SKILL.md"

    final case class SkillInfo(
      skillDir: os.Path,
      skillName: String,
      subpath: String,
      description: String,
      targetPath: os.Path,
      size: Long,
      group: Option[GroupName],
    ) {
      def displayName: String = SkillGroups.qualifiedName(group, skillName)
    }

    val rootSkillInfos: List[SkillInfo] =
      if os.exists(rootSkillPath) then {
        val content = os.read(rootSkillPath)
        if !Yaml.hasValidFrontmatter(content) then {
          System.err.println("Error: Invalid SKILL.md (missing YAML frontmatter)".red)
          throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
        } else {
          val frontmatterName = Yaml.extractYamlField(content, "name")
          val skillName       =
            if frontmatterName.nonEmpty then frontmatterName
            else repoName.getOrElse(repoDir.last)
          List(
            SkillInfo(
              skillDir = repoDir,
              skillName = skillName,
              subpath = "",
              description = Yaml.extractYamlField(content, "description"),
              targetPath = targetDir / skillName,
              size = getDirectorySize(repoDir),
              group = none[GroupName],
            )
          )
        }
      } else
        Nil

    val skillInfos: List[SkillInfo] =
      if rootSkillInfos.nonEmpty then rootSkillInfos
      else {
        val skillDirs = SkillMdFinder.listSkillMds(repoDir).map(_ / os.up)

        if skillDirs.isEmpty then {
          System.err.println("Error: No SKILL.md files found in repository".red)
          throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
        } else {
          val sourceGroups = SkillGroups.detectSourceGroups(repoDir, skillDirs)
          printGroupWarnings(sourceGroups.warnings)

          val fromDirs = skillDirs.flatMap { skillDir =>
            val skillMdPath = skillDir / "SKILL.md"
            val content     = os.read(skillMdPath)

            if !Yaml.hasValidFrontmatter(content) then none[SkillInfo]
            else {
              val skillName   = skillDir.last
              val subpath     = skillDir.relativeTo(repoDir).toString
              val description = Yaml.extractYamlField(content, "description")
              val group       = sourceGroups.byDir.get(skillDir)
              val targetPath  = SkillGroups.skillPath(targetDir, layout, group, skillName)
              val size        = getDirectorySize(skillDir)
              SkillInfo(skillDir, skillName, subpath, description, targetPath, size, group).some
            }
          }

          if fromDirs.isEmpty then {
            System.err.println("Error: No valid SKILL.md files found".red)
            throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
          } else
            fromDirs
        }
      }

    println(s"Found ${skillInfos.length} skill(s)\n".dim)

    val skillsToInstall: List[SkillInfo] =
      if !options.yes && skillInfos.length > 1 then {
        val labels = skillInfos.map { info =>
          skillLabel(info.displayName, info.subpath, info.size)
        }

        aiskills.cli.SigintHandler.install()
        val result = Prompts.sync.use { prompts =>
          prompts.run(CliDefaults.mandatoryMultiChoiceAllSelected("Select skills to install", labels)) match {
            case Completion.Finished(selectedLabels) =>
              selectByLabel(labels, skillInfos, selectedLabels).asRight

            case Completion.Fail(CompletionError.Interrupted) =>
              println("\n\nCancelled by user".yellow)
              0.asLeft

            case Completion.Fail(CompletionError.Error(msg)) =>
              System.err.println(s"Error: $msg")
              1.asLeft
          }
        }
        result match {
          case Left(code) => throw SkillInstallException(code) // scalafix:ok DisableSyntax.throw
          case Right(list) => list
        }
      } else
        skillInfos

    if skillsToInstall.nonEmpty then {
      val skippedClashes = List.newBuilder[String]

      val (installedCount, _) =
        skillsToInstall.foldLeft((0, BulkDecision.Undecided: BulkDecision)) {
          case ((count, bulk), info) =>
            def doInstall(): Int = {
              if os.exists(info.targetPath) then {
                val existingSubpath = existingSubpathLabel(info.targetPath)
                println(
                  s"Replacing: ${skillNameWithSubpath(SkillGroups.existingSkillName(info.targetPath), existingSubpath)} -> ${skillNameWithSubpath(info.displayName, info.subpath)}".dim
                )
                os.remove.all(info.targetPath)
              } else ()
              os.makeDir.all(targetDir)
              if !isPathInside(info.targetPath, targetDir) then {
                System.err.println("Security error: Installation path outside target directory".red)
                count
              } else {
                ensureGroupFolder(targetDir, layout, info.group)
                SkillFiles.copyWithoutGit(info.skillDir, info.targetPath, replaceExisting = true)
                SkillMetadata.writeInstalledSkillMetadata(
                  info.targetPath,
                  buildMetadataFromSource(sourceInfo, info.skillDir, repoDir).withGroup(info.group),
                )
                println(s"\u2705 Installed: ${skillNameWithSubpath(info.displayName, info.subpath)}".green)
                count + 1
              }
            }

            val incoming = buildMetadataFromSource(sourceInfo, info.skillDir, repoDir)
            val clash    = SkillGroups.folderClash(targetDir, layout, info.group, info.skillName)

            if clash.isDefined then {
              clash.foreach(c => System.err.println(s"Error: ${SkillGroups.renderFolderClash(c)}".red))
              (count, bulk)
            } else if !os.exists(info.targetPath) then {
              // No conflict — check marketplace warning and install
              if !isProject && MarketplaceSkills.anthropicMarketplaceSkills.contains(info.skillName) then {
                System
                  .err
                  .println(
                    s"\n\u26a0\ufe0f  Warning: '${info.skillName}' matches an Anthropic marketplace skill".yellow
                  )
                System.err.println("   Installing globally may conflict with Claude Code plugins.".dim)
                System.err.println("   If you re-enable Claude plugins, this will be overwritten.".dim)
                System.err.println("   Recommend: Use --project flag for conflict-free installation.\n".dim)
              } else ()
              os.makeDir.all(targetDir)
              if !isPathInside(info.targetPath, targetDir) then {
                System.err.println("Security error: Installation path outside target directory".red)
                (count, bulk)
              } else {
                ensureGroupFolder(targetDir, layout, info.group)
                SkillFiles.copyWithoutGit(info.skillDir, info.targetPath, replaceExisting = true)
                SkillMetadata.writeInstalledSkillMetadata(
                  info.targetPath,
                  buildMetadataFromSource(sourceInfo, info.skillDir, repoDir).withGroup(info.group),
                )
                println(s"\u2705 Installed: ${skillNameWithSubpath(info.displayName, info.subpath)}".green)
                (count + 1, bulk)
              }
            } else if options.yes then SkillGroups.foreignSkill(info.targetPath, info.group, incoming.some) match {
              case Some(existing) =>
                printForeignClash(info.displayName, existing, info.targetPath / os.up)
                skippedClashes += s"${info.displayName} (clashes with $existing)"
                (count, bulk)
              case None => (doInstall(), bulk)
            }
            else
              bulk match {
                case BulkDecision.OverwriteAll =>
                  (doInstall(), bulk)

                case BulkDecision.SkipAll =>
                  println(s"Skipped: ${skillNameWithSubpath(info.displayName, info.subpath)}".yellow)
                  (count, bulk)

                case BulkDecision.Undecided =>
                  val existingSubpath = existingSubpathLabel(info.targetPath)
                  println(
                    s"   Existing: ${skillNameWithSubpath(SkillGroups.existingSkillName(info.targetPath), existingSubpath)}".dim
                  )
                  println(s"   New:      ${skillNameWithSubpath(info.displayName, info.subpath)}".dim)
                  OverwritePrompt.askOverwriteChoice(
                    info.displayName,
                    s"Skill '${info.displayName}' already exists. Replace with '${skillNameWithSubpath(info.displayName, info.subpath)}'?",
                  ) match {
                    case Left(code) =>
                      throw SkillInstallException(code) // scalafix:ok DisableSyntax.throw

                    case Right(OverwriteChoice.Yes) =>
                      (doInstall(), BulkDecision.Undecided)

                    case Right(OverwriteChoice.No) =>
                      println(s"Skipped: ${skillNameWithSubpath(info.displayName, info.subpath)}".yellow)
                      (count, BulkDecision.Undecided)

                    case Right(OverwriteChoice.Rename) =>
                      OverwritePrompt.askNewSkillName(
                        info.displayName,
                        info.targetPath / os.up,
                        renameSuggestion(layout, info.group, info.skillName),
                      ) match {
                        case Left(code) =>
                          throw SkillInstallException(code) // scalafix:ok DisableSyntax.throw
                        case Right(newName) =>
                          installSkillWithRename(
                            info.skillDir,
                            info.targetPath / os.up,
                            newName,
                            buildMetadataFromSource(sourceInfo, info.skillDir, repoDir).withGroup(info.group),
                          )
                          println(
                            s"\u2705 Installed: ${skillNameWithSubpath(info.displayName, info.subpath)} as $newName".green
                          )
                          (count + 1, BulkDecision.Undecided)
                      }

                    case Right(OverwriteChoice.YesToAll) =>
                      (doInstall(), BulkDecision.OverwriteAll)

                    case Right(OverwriteChoice.NoToAll) =>
                      println(s"Skipped: ${skillNameWithSubpath(info.displayName, info.subpath)}".yellow)
                      (count, BulkDecision.SkipAll)
                  }
              }
        }

      println(s"\n\u2705 Installation complete: $installedCount skill(s) installed".green)

      val skipped = skippedClashes.result()
      if skipped.nonEmpty then {
        System.err.println(s"\nSkipped ${skipped.length} skill(s) because of a name clash with --yes:".yellow)
        skipped.foreach(line => System.err.println(s"  - $line".yellow))
        System.err.println("  Run the install without --yes and select Rename to keep both.".dim)
      } else ()
    } else ()
  }

  private def buildMetadataFromSource(
    sourceInfo: InstallSourceInfo,
    skillDir: os.Path,
    repoDir: os.Path,
  ): SkillSourceMetadata =
    if sourceInfo.sourceType === SkillSourceType.Local
    then buildLocalMetadata(
      sourceInfo,
      skillDir,
      localSourceHash(skillDir)
    )
    else {
      val subpath = skillDir.relativeTo(repoDir).toString
      buildGitMetadata(sourceInfo, subpath, gitSourceHash(repoDir, subpath))
    }

  /** The version of a skill folder in a cloned repository, or `None` when it cannot be computed. */
  private[commands] def gitSourceHash(repoDir: os.Path, subpath: String): Option[ContentHash] =
    SkillHash.sourceGitTreeHash(repoDir, SkillSourceMetadata.normalizeSubpath(subpath.some)).toOption

  /** The version of a local source folder, or `None` when it cannot be computed. */
  private[commands] def localSourceHash(skillDir: os.Path): Option[ContentHash] =
    SkillHash.sourceDirectoryHash(skillDir).toOption

  private[commands] def buildGitMetadata(
    sourceInfo: InstallSourceInfo,
    subpath: String,
    sourceHash: Option[ContentHash],
  ): SkillSourceMetadata =
    SkillSourceMetadata(
      source = sourceInfo.source,
      sourceType = SkillSourceType.Git,
      repoUrl = sourceInfo.repoUrl,
      branch = sourceInfo.branch,
      authMethod = sourceInfo.authMethod,
      subpath = subpath.some,
      localPath = none[String],
      commit = sourceInfo.commit,
      sourceHash = sourceHash,
      installedHash = none[ContentHash],
      installedAt = aiskills.core.utils.isoNow(),
      checkedAt = none[String],
    )

  private[commands] def buildLocalMetadata(
    sourceInfo: InstallSourceInfo,
    skillDir: os.Path,
    sourceHash: Option[ContentHash],
  ): SkillSourceMetadata =
    SkillSourceMetadata(
      source = sourceInfo.source,
      sourceType = SkillSourceType.Local,
      repoUrl = none[RepoUrl],
      branch = none[GitBranch],
      authMethod = none[GitAuthMethod],
      subpath = none[String],
      localPath = skillDir.toString.some,
      commit = none[GitCommitHash],
      sourceHash = sourceHash,
      installedHash = none[ContentHash],
      installedAt = aiskills.core.utils.isoNow(),
      checkedAt = none[String],
    )

  private enum ConflictResolution {
    case Overwrite
    case Skip
    case Rename(newName: String)
    case NoConflict
  }

  private def resolveConflict(
    skillName: String,
    targetPath: os.Path,
    targetDir: os.Path,
    renameDefault: String,
    foreign: Option[String],
    isProject: Boolean,
    skipPrompt: Boolean,
  ): ConflictResolution = {
    if os.exists(targetPath) then {
      if skipPrompt && foreign.isDefined then {
        foreign.foreach(existing => printForeignClash(skillName, existing, targetDir))
        ConflictResolution.Skip
      } else if skipPrompt then {
        println(s"Overwriting: $skillName (all existing files and folders will be removed)".dim)
        os.remove.all(targetPath)
        ConflictResolution.Overwrite
      } else {
        val options = List(
          "Overwrite    — Replace the existing skill",
          "Skip         — Keep the existing skill",
          s"${"Rename".yellow}       — Keep both (install under a new name)",
        )
        aiskills.cli.SigintHandler.install()
        val result  = Prompts.sync.use { prompts =>
          println(
            s"\u26a0 All existing files and folders in '$skillName' will be removed if you choose to overwrite.".yellow
          )
          prompts.singleChoice(s"Skill '$skillName' already exists. What would you like to do?".yellow, options) match {
            case Completion.Finished(selected) =>
              if selected.startsWith("Overwrite") then {
                os.remove.all(targetPath)
                ConflictResolution.Overwrite.asRight
              } else if selected.contains("Rename") then {
                OverwritePrompt.askNewSkillName(skillName, targetDir, renameDefault) match {
                  case Left(code) => code.asLeft
                  case Right(newName) => ConflictResolution.Rename(newName).asRight
                }
              } else ConflictResolution.Skip.asRight
            case Completion.Fail(CompletionError.Interrupted) =>
              println("\n\nCancelled by user".yellow)
              0.asLeft
            case Completion.Fail(CompletionError.Error(_)) =>
              ConflictResolution.Skip.asRight
          }
        }
        result match {
          case Left(code) => throw SkillInstallException(code) // scalafix:ok DisableSyntax.throw
          case Right(v) => v
        }
      }
    } else {
      if !isProject && MarketplaceSkills.anthropicMarketplaceSkills.contains(skillName) then {
        System.err.println(s"\n\u26a0\ufe0f  Warning: '$skillName' matches an Anthropic marketplace skill".yellow)
        System.err.println("   Installing globally may conflict with Claude Code plugins.".dim)
        System.err.println("   If you re-enable Claude plugins, this will be overwritten.".dim)
        System.err.println("   Recommend: Use --project flag for conflict-free installation.\n".dim)
      } else ()
      ConflictResolution.NoConflict
    }
  }

  /** Install a skill under a new name (rename flow). */
  /** Warn that `--yes` skipped a skill because another group's skill uses its folder. */
  private def printForeignClash(incoming: String, existing: String, dir: os.Path): Unit = {
    System
      .err
      .println(
        s"Warning: Skipped: '$incoming' clashes with '$existing' in ${Dirs.displayPath(dir)}. --yes does not replace a skill of another group.".yellow
      )
  }

  private def printGroupWarnings(warnings: List[String]): Unit =
    warnings.foreach(w => System.err.println(s"Warning: $w".yellow))

  /** Write the plugin manifest of a group folder when the agent uses the plugin layout. */
  private def ensureGroupFolder(targetDir: os.Path, layout: SkillLayout, group: Option[GroupName]): Unit =
    (layout, group) match {
      case (SkillLayout.PluginDir, Some(g)) => SkillGroups.ensureGroupManifest(targetDir, g)
      case (SkillLayout.PluginDir, None) | (SkillLayout.Flat, _) => ()
    }

  /** The default new name on Rename: `group-skill` for a grouped skill in a flat folder, else `skill-copy`. */
  private[commands] def renameSuggestion(layout: SkillLayout, group: Option[GroupName], skillName: String): String =
    (layout, group) match {
      case (SkillLayout.Flat, Some(g)) => s"${g.value}-$skillName"
      case (SkillLayout.PluginDir, _) | (SkillLayout.Flat, None) => s"$skillName-copy"
    }

  private def installSkillWithRename(
    sourceDir: os.Path,
    targetDir: os.Path,
    newName: String,
    metadata: SkillSourceMetadata,
  ): Unit = {
    val targetPath = targetDir / newName
    os.makeDir.all(targetDir)
    if !isPathInside(targetPath, targetDir) then {
      System.err.println("Security error: Installation path outside target directory".red)
      throw SkillInstallException(1) // scalafix:ok DisableSyntax.throw
    } else {
      SkillFiles.copyWithoutGit(sourceDir, targetPath, replaceExisting = true)
      val skillMdPath = targetPath / "SKILL.md"
      if os.exists(skillMdPath) then {
        val content = os.read(skillMdPath)
        val updated = Yaml.replaceYamlField(content, "name", newName)
        os.write.over(skillMdPath, updated)
      } else ()
      SkillMetadata.writeInstalledSkillMetadata(targetPath, metadata.withName(newName))
    }
  }
}
