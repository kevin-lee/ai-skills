package aiskills.cli.commands

import OverwritePrompt.{BulkDecision, OverwriteChoice}
import aiskills.cli.CliDefaults
import aiskills.core.utils.{
  AgentsMd,
  Dirs,
  SkillFiles,
  SkillGroups,
  SkillHash,
  SkillMetadata,
  Skills,
  TerminalWidth,
  Yaml
}
import aiskills.core.{Agent, GroupName, Skill, SkillLayout, SkillLocation, SkillSourceMetadata, SyncOptions, given}
import cats.syntax.all.*
import cue4s.*
import extras.scala.io.syntax.color.*

object Sync {

  /** Sync skills between agent directories. */
  def syncSkills(options: SyncOptions): Unit =
    (options.from, options.to) match {
      // Interactive mode: no flags provided
      case (None, None) =>
        interactiveSync(options.yes)

      // Non-interactive: from/to specified
      case (Some((sourceLocation, from)), Some(targets)) =>
        val targetLocations = options.targetLocations.toList

        if options.skillNames.nonEmpty then {
          // Specific skill(s)
          val sourceSkills = Skills.findSkillsByAgent(from, sourceLocation)

          // Each name is `skill`, `group:skill` or `group`.
          val (notFound, foundLists) = options.skillNames.partitionMap { name =>
            SkillGroups.resolveRef(name, sourceSkills).leftMap {
              case SkillGroups.SkillRefError.NotFound(input) => input
              case error @ SkillGroups.SkillRefError.Ambiguous(_, _) => SkillGroups.renderRefError(error)
            }
          }
          val found                  = foundLists.flatten.distinctBy(_.path)

          if notFound.nonEmpty then {
            System
              .err
              .println(
                s"Error: Skill(s) not found in ${from.toString} (${sourceLocation.toString.toLowerCase}): ${notFound.mkString(", ")}".red
              )
            sys.exit(1)
          }

          syncToTargets(targets, from, targetLocations) { (target, locations) =>
            syncSelectedSkillsWithLocations(found, from, target, sourceLocation, locations, options.yes)
          }
        } else {
          // All skills
          syncToTargets(targets, from, targetLocations) { (target, locations) =>
            syncAllSkillsWithLocations(from, target, sourceLocation, locations, options.yes)
          }
        }

      case _ =>
        System.err.println("Error: Invalid flag combination.".red)
        System.err.println("Usage:")
        System.err.println("")
        System.err.println("  <location> should be either 'project' or 'global'")
        System.err.println("")
        System
          .err
          .println(
            "  aiskills sync                                                                    # Interactive"
          )
        System
          .err
          .println(
            "  aiskills sync <skill> [<skill>...] --from <location>:<agent> --to <agent> --project    # Specific skill(s)"
          )
        System
          .err
          .println(
            "  aiskills sync --from <location>:<agent> --to <agent> --project                   # All skills"
          )
        System
          .err
          .println(
            "  aiskills sync --from <location>:<agent> --to all --project --global              # All skills to all"
          )
        sys.exit(1)
    }

  private def syncAllSkillsWithLocations(
    from: Agent,
    to: Agent,
    sourceLocation: SkillLocation,
    targetLocations: List[SkillLocation],
    yes: Boolean,
  ): Unit = {
    if from === to then println(s"Skipped: source and target are the same agent (${from.toString})".yellow)
    else {
      val effectiveLocations = effectiveTargetLocations(from, to, sourceLocation, targetLocations)
      val sourceSkills       = Skills.findSkillsByAgent(from, sourceLocation)

      if effectiveLocations.isEmpty then ()
      else if sourceSkills.isEmpty then println(
        s"No skills found in ${from.toString} (${sourceLocation.toString.toLowerCase}).".yellow
      )
      else {
        val targetLabel = effectiveLocations.map(_.toString.toLowerCase).mkString(" and ")
        println(
          s"Syncing ${sourceSkills.length} skill(s) from ${from.toString} (${sourceLocation.toString.toLowerCase}) to ${to.toString} ($targetLabel)...".dim
        )

        val (synced, _) =
          sourceSkills.foldLeft((0, BulkDecision.Undecided: BulkDecision)) {
            case ((count, bulk), s) =>
              effectiveLocations.foldLeft((count, bulk)) {
                case ((count, bulk), targetLocation) =>
                  val targetDir  = Dirs.getSkillsDir(to, targetLocation)
                  val targetPath = SkillGroups.skillPath(targetDir, Agent.groupLayout(to), s.group, s.name)

                  def doSync(): Int = {
                    if os.exists(targetPath) then {
                      println(s"Overwriting: ${s.qualifiedName} (all existing files and folders will be removed)".dim)
                      os.remove.all(targetPath)
                    } else ()
                    prepareTargetDir(targetDir, to, s)
                    SkillFiles.copyWithoutGit(s.path, targetPath, replaceExisting = true)
                    dropProjectCheckedAt(targetPath, targetLocation)
                    recordGroup(targetPath, s.group)
                    println(
                      s"\u2705 Synced: ${s.qualifiedName} -> ${to.toString} (${targetLocation.toString.toLowerCase})".green
                    )
                    count + 1
                  }

                  val clash   = SkillGroups.folderClash(targetDir, Agent.groupLayout(to), s.group, s.name)
                  val foreign = SkillGroups.foreignSkill(targetPath, s.group, sourceOrigin(s))

                  if clash.isDefined then {
                    clash.foreach(c => System.err.println(s"Error: ${SkillGroups.renderFolderClash(c)}".red))
                    (count, bulk)
                  } else if !os.exists(targetPath) then {
                    prepareTargetDir(targetDir, to, s)
                    SkillFiles.copyWithoutGit(s.path, targetPath, replaceExisting = true)
                    dropProjectCheckedAt(targetPath, targetLocation)
                    recordGroup(targetPath, s.group)
                    println(
                      s"\u2705 Synced: ${s.qualifiedName} -> ${to.toString} (${targetLocation.toString.toLowerCase})".green
                    )
                    (count + 1, bulk)
                  } else if yes then foreign match {
                    case Some(existing) =>
                      System
                        .err
                        .println(
                          s"Warning: Skipped: '${s.qualifiedName}' clashes with '$existing' in ${Dirs.displayPath(targetPath / os.up)}. --yes does not replace a skill of another group.".yellow
                        )
                      (count, bulk)
                    case None => (doSync(), bulk)
                  }
                  else
                    bulk match {
                      case BulkDecision.OverwriteAll =>
                        (doSync(), bulk)

                      case BulkDecision.SkipAll =>
                        println(s"Skipped: ${s.qualifiedName}".yellow)
                        (count, bulk)

                      case BulkDecision.Undecided =>
                        val pathLabel = Dirs.displaySkillsDir(to, targetLocation)
                        OverwritePrompt.askOverwriteChoice(
                          s.qualifiedName,
                          s"Skill '${s.qualifiedName}' already exists in ${to.toString} (${targetLocation.toString.toLowerCase}): $pathLabel. What would you like to do?",
                        ) match {
                          case Left(code) => sys.exit(code)

                          case Right(OverwriteChoice.Yes) =>
                            (doSync(), BulkDecision.Undecided)

                          case Right(OverwriteChoice.No) =>
                            println(s"Skipped: ${s.qualifiedName}".yellow)
                            (count, BulkDecision.Undecided)

                          case Right(OverwriteChoice.Rename) =>
                            OverwritePrompt.askNewSkillName(
                              s.qualifiedName,
                              targetPath / os.up,
                              Install.renameSuggestion(Agent.groupLayout(to), s.group, s.name),
                            ) match {
                              case Left(code) => sys.exit(code)
                              case Right(newName) =>
                                syncSkillWithRename(s.path, targetPath / os.up, newName, to, targetLocation)
                                (count + 1, BulkDecision.Undecided)
                            }

                          case Right(OverwriteChoice.YesToAll) =>
                            (doSync(), BulkDecision.OverwriteAll)

                          case Right(OverwriteChoice.NoToAll) =>
                            println(s"Skipped: ${s.qualifiedName}".yellow)
                            (count, BulkDecision.SkipAll)
                        }
                    }
              }
          }

        println(
          s"\n\u2705 Sync complete: $synced skill(s) synced from ${from.toString} to ${to.toString}".green
        )

        effectiveLocations.foreach { targetLocation =>
          AgentsMd.updateAgentsMdForAgent(to, targetLocation)
        }
      }
    }
  }

  private def syncSelectedSkillsWithLocations(
    selectedSkills: List[Skill],
    from: Agent,
    to: Agent,
    sourceLocation: SkillLocation,
    targetLocations: List[SkillLocation],
    yes: Boolean,
  ): Unit = {
    lazy val effectiveLocations = effectiveTargetLocations(from, to, sourceLocation, targetLocations)

    if from === to then println(s"Skipped: source and target are the same agent (${from.toString})".yellow)
    else if effectiveLocations.isEmpty then ()
    else if selectedSkills.isEmpty then println("No skills selected.".yellow)
    else {
      val targetLabel = effectiveLocations.map(_.toString.toLowerCase).mkString(" and ")
      println(
        s"Syncing ${selectedSkills.length} skill(s) from ${from.toString} (${sourceLocation.toString.toLowerCase}) to ${to.toString} ($targetLabel)...".dim
      )

      val (synced, _) =
        selectedSkills.foldLeft((0, BulkDecision.Undecided: BulkDecision)) {
          case ((count, bulk), s) =>
            effectiveLocations.foldLeft((count, bulk)) {
              case ((count, bulk), targetLocation) =>
                val targetDir  = Dirs.getSkillsDir(to, targetLocation)
                val targetPath = SkillGroups.skillPath(targetDir, Agent.groupLayout(to), s.group, s.name)

                def doSync(): Int = {
                  if os.exists(targetPath) then {
                    println(s"Overwriting: ${s.qualifiedName} (all existing files and folders will be removed)".dim)
                    os.remove.all(targetPath)
                  } else ()
                  prepareTargetDir(targetDir, to, s)
                  SkillFiles.copyWithoutGit(s.path, targetPath, replaceExisting = true)
                  dropProjectCheckedAt(targetPath, targetLocation)
                  recordGroup(targetPath, s.group)
                  println(
                    s"\u2705 Synced: ${s.qualifiedName} -> ${to.toString} (${targetLocation.toString.toLowerCase})".green
                  )
                  count + 1
                }

                val clash   = SkillGroups.folderClash(targetDir, Agent.groupLayout(to), s.group, s.name)
                val foreign = SkillGroups.foreignSkill(targetPath, s.group, sourceOrigin(s))

                if clash.isDefined then {
                  clash.foreach(c => System.err.println(s"Error: ${SkillGroups.renderFolderClash(c)}".red))
                  (count, bulk)
                } else if !os.exists(targetPath) then {
                  prepareTargetDir(targetDir, to, s)
                  SkillFiles.copyWithoutGit(s.path, targetPath, replaceExisting = true)
                  dropProjectCheckedAt(targetPath, targetLocation)
                  recordGroup(targetPath, s.group)
                  println(
                    s"\u2705 Synced: ${s.qualifiedName} -> ${to.toString} (${targetLocation.toString.toLowerCase})".green
                  )
                  (count + 1, bulk)
                } else if yes then foreign match {
                  case Some(existing) =>
                    System
                      .err
                      .println(
                        s"Warning: Skipped: '${s.qualifiedName}' clashes with '$existing' in ${Dirs.displayPath(targetPath / os.up)}. --yes does not replace a skill of another group.".yellow
                      )
                    (count, bulk)
                  case None => (doSync(), bulk)
                }
                else
                  bulk match {
                    case BulkDecision.OverwriteAll =>
                      (doSync(), bulk)

                    case BulkDecision.SkipAll =>
                      println(s"Skipped: ${s.qualifiedName}".yellow)
                      (count, bulk)

                    case BulkDecision.Undecided =>
                      val pathLabel = Dirs.displaySkillsDir(to, targetLocation)
                      OverwritePrompt.askOverwriteChoice(
                        s.qualifiedName,
                        s"Skill '${s.qualifiedName}' already exists in ${to.toString} (${targetLocation.toString.toLowerCase}): $pathLabel. What would you like to do?",
                      ) match {
                        case Left(code) => sys.exit(code)

                        case Right(OverwriteChoice.Yes) =>
                          (doSync(), BulkDecision.Undecided)

                        case Right(OverwriteChoice.No) =>
                          println(s"Skipped: ${s.qualifiedName}".yellow)
                          (count, BulkDecision.Undecided)

                        case Right(OverwriteChoice.Rename) =>
                          OverwritePrompt.askNewSkillName(
                            s.qualifiedName,
                            targetPath / os.up,
                            Install.renameSuggestion(Agent.groupLayout(to), s.group, s.name),
                          ) match {
                            case Left(code) => sys.exit(code)
                            case Right(newName) =>
                              syncSkillWithRename(s.path, targetPath / os.up, newName, to, targetLocation)
                              (count + 1, BulkDecision.Undecided)
                          }

                        case Right(OverwriteChoice.YesToAll) =>
                          (doSync(), BulkDecision.OverwriteAll)

                        case Right(OverwriteChoice.NoToAll) =>
                          println(s"Skipped: ${s.qualifiedName}".yellow)
                          (count, BulkDecision.SkipAll)
                      }
                  }
            }
        }

      println(
        s"\n\u2705 Sync complete: $synced skill(s) synced from ${from.toString} to ${to.toString}".green
      )

      effectiveLocations.foreach { targetLocation =>
        AgentsMd.updateAgentsMdForAgent(to, targetLocation)
      }
    }
  }

  /** Remove the target locations whose skills dir is the source dir, and print one line for each.
    * Then print the shared dir note for each remaining location.
    */
  private def effectiveTargetLocations(
    from: Agent,
    to: Agent,
    sourceLocation: SkillLocation,
    targetLocations: List[SkillLocation],
  ): List[SkillLocation] = {
    val sourceDir                     = Dirs.getSkillsDir(from, sourceLocation)
    val (sameDir, effectiveLocations) =
      targetLocations.partition(targetLocation => Dirs.getSkillsDir(to, targetLocation) === sourceDir)

    sameDir.foreach { targetLocation =>
      println(
        s"Skipped: ${from.toString} (${sourceLocation.toString.toLowerCase}) and ${to.toString} (${targetLocation.toString.toLowerCase}) use the same folder (${Dirs.displaySkillsDir(to, targetLocation)}).".yellow
      )
    }
    effectiveLocations.foreach { targetLocation =>
      InteractiveHelper.sharedDirNote(to, targetLocation).foreach(note => println(note.yellow))
    }
    effectiveLocations
  }

  /** Remove the targets that are the source agent or that use a skills dir of an earlier target,
    * print one line for each skipped target, then call `f` for each kept agent with its locations.
    */
  private def syncToTargets(
    targets: List[Agent],
    from: Agent,
    targetLocations: List[SkillLocation],
  )(f: (Agent, List[SkillLocation]) => Unit): Unit = {
    val deduped = Dirs.dedupeAgentLocationTargets(targets.filterNot(_ === from), targetLocations)
    InteractiveHelper.printSkippedTargets(deduped.skipped)

    deduped.kept.map { case (agent, _) => agent }.distinct.foreach { agent =>
      f(agent, deduped.kept.collect { case (a, location) if a === agent => location })
    }
  }

  /** Project skills never keep `checkedAt`, even when copied from a global skill. */
  private def forTargetLocation(meta: SkillSourceMetadata, targetLocation: SkillLocation): SkillSourceMetadata =
    targetLocation match {
      case SkillLocation.Global => meta
      case SkillLocation.Project => meta.withCheckedAt(none[String])
    }

  /** Drop `checkedAt` from a skill copied into a project directory. */
  private def dropProjectCheckedAt(targetPath: os.Path, targetLocation: SkillLocation): Unit =
    targetLocation match {
      case SkillLocation.Project =>
        SkillMetadata.readSkillMetadata(targetPath).foreach { meta =>
          if meta.checkedAt.isDefined
          then SkillMetadata.writeSkillMetadata(
            targetPath,
            forTargetLocation(meta, targetLocation)
          )
          else ()
        }
      case SkillLocation.Global => ()
    }

  /** Sync a skill under a new name (rename flow). */
  /** The metadata of a skill, to tell a resync of the same skill from a clash. */
  private def sourceOrigin(skill: Skill): Option[SkillSourceMetadata] =
    SkillMetadata.readSkillMetadata(skill.path)

  /** Create the target skills folder, and the group manifest when the target agent uses the plugin layout. */
  private def prepareTargetDir(targetDir: os.Path, to: Agent, skill: Skill): Unit = {
    os.makeDir.all(targetDir)
    (Agent.groupLayout(to), skill.group) match {
      case (SkillLayout.PluginDir, Some(group)) => SkillGroups.ensureGroupManifest(targetDir, group)
      case (SkillLayout.PluginDir, None) | (SkillLayout.Flat, _) => ()
    }
  }

  /** Keep the group in the copied `.aiskills.json` when the source has it only in its plugin folder. */
  private def recordGroup(targetPath: os.Path, group: Option[GroupName]): Unit =
    SkillMetadata.readSkillMetadata(targetPath).foreach { meta =>
      if meta.group.isEmpty && group.isDefined then SkillMetadata.writeSkillMetadata(targetPath, meta.withGroup(group))
      else ()
    }

  private def syncSkillWithRename(
    sourcePath: os.Path,
    targetDir: os.Path,
    newName: String,
    to: Agent,
    targetLocation: SkillLocation,
  ): Unit = {
    val newTargetPath = targetDir / newName
    os.makeDir.all(targetDir)
    SkillFiles.copyWithoutGit(sourcePath, newTargetPath, replaceExisting = true)
    val skillMdPath   = newTargetPath / "SKILL.md"
    if os.exists(skillMdPath) then {
      val content = os.read(skillMdPath)
      val updated = Yaml.replaceYamlField(content, "name", newName)
      os.write.over(skillMdPath, updated)
    } else ()
    // Update .aiskills.json name field if metadata exists. An unedited copy gets a new installed hash that
    // includes the renamed `name:`. An edited copy keeps its recorded hash, so it stays reported as locally
    // changed and is not overwritten without --force.
    SkillMetadata.readSkillMetadata(newTargetPath).foreach { meta =>
      val renamed = forTargetLocation(meta.withName(newName), targetLocation)
      Update.localState(meta.installedHash, SkillHash.directoryHash(sourcePath).toOption) match {
        case Update.LocalState.Clean =>
          SkillMetadata.writeInstalledSkillMetadata(newTargetPath, renamed)
        case Update.LocalState.Modified | Update.LocalState.Unknown =>
          SkillMetadata.writeSkillMetadata(newTargetPath, renamed)
      }
    }
    println(
      s"\u2705 Synced: ${sourcePath.last} as $newName -> ${to.toString} (${targetLocation.toString.toLowerCase})".green
    )
  }

  private def interactiveSync(yes: Boolean): Unit = {
    val allSkills = Skills.findAllSkills()

    if allSkills.isEmpty then {
      println("No skills installed. Install skills first:")
      println(s"  ${"aiskills install anthropics/skills".cyan}")
    } else {
      // Step 1: Pick source location
      val sourceLocation: SkillLocation =
        InteractiveHelper.reportLocationResolutionThen("Syncing", InteractiveHelper.resolveLocations(allSkills)) {
          case Some(location) => location
          case None =>
            val options = List("global", "project")
            aiskills.cli.SigintHandler.install()
            val result  = Prompts.sync.use { prompts =>
              prompts.singleChoice("Select source location", options) match {
                case Completion.Finished(selected) =>
                  selected match {
                    case "project" => SkillLocation.Project.asRight
                    case _ => SkillLocation.Global.asRight
                  }
                case Completion.Fail(CompletionError.Interrupted) =>
                  println("\n\nCancelled by user".yellow)
                  0.asLeft
                case Completion.Fail(CompletionError.Error(msg)) =>
                  System.err.println(s"Error: $msg")
                  1.asLeft
              }
            }
            result match {
              case Left(code) => sys.exit(code)
              case Right(v) => v
            }
        }

      // Step 2: Pick source agent (filtered by source location)
      val skillsForSource  = allSkills.filter(_.location === sourceLocation)
      val skillsByAgent    = skillsForSource.groupBy(_.agent)
      val agentsWithCounts = Agent.all.flatMap { agent =>
        skillsByAgent.get(agent).map(skills => (agent, skills.length))
      }

      if agentsWithCounts.isEmpty then println(
        s"No skills found in ${sourceLocation.toString.toLowerCase} scope.".yellow
      )
      else {
        val sourceAgent: Option[Agent] =
          InteractiveHelper.reportAgentResolutionThen(
            InteractiveHelper.resolveAgents(agentsWithCounts),
            skillsForSource
          ) {
            case Some(agent) => agent.some
            case None =>
              val agentLabels = agentsWithCounts.map { (a, count) =>
                InteractiveHelper.buildAgentLabel(a, count, skillsForSource)
              }
              aiskills.cli.SigintHandler.install()

              val result = Prompts.sync.use { prompts =>
                prompts.singleChoice("Select source agent", agentLabels) match {
                  case Completion.Finished(selectedLabel) =>
                    agentsWithCounts
                      .map { case (agent, _) => agent }
                      .find(a => selectedLabel.contains(a.toString))
                      .asRight
                  case Completion.Fail(CompletionError.Interrupted) =>
                    println("\n\nCancelled by user".yellow)
                    0.asLeft
                  case Completion.Fail(CompletionError.Error(msg)) =>
                    System.err.println(s"Error: $msg")
                    1.asLeft
                }
              }
              result match {
                case Left(code) => sys.exit(code)
                case Right(v) => v
              }
          }

        sourceAgent match {
          case None =>
            println("No agent selected.".yellow)
          case Some(from) =>
            // Step 3: Pick skills to sync
            val sourceSkills = Skills.findSkillsByAgent(from, sourceLocation).sortBy(_.name)

            val terminalWidth  = TerminalWidth.getTerminalWidth()
            val cue4sPrefixLen = 4 // " ◉ "
            val namePadLen     = 25
            val maxDescLen     =
              (terminalWidth - cue4sPrefixLen - namePadLen - 1).max(10) // -1 for space between name and desc
            val skillLabels    = sourceSkills.map { s =>
              val desc =
                if s.description.length > maxDescLen then s.description.take(maxDescLen - 3) + "..."
                else s.description
              s"${s.qualifiedName.padTo(namePadLen, ' ')} $desc"
            }

            val selectedSkills = {
              aiskills.cli.SigintHandler.install()
              val result = Prompts.sync.use { prompts =>
                prompts.run(CliDefaults.mandatoryMultiChoiceAllSelected("Select skills to sync", skillLabels)) match {
                  case Completion.Finished(selectedLabels) =>
                    sourceSkills.filter(s => selectedLabels.exists(_.startsWith(s"${s.qualifiedName} "))).asRight
                  case Completion.Fail(CompletionError.Interrupted) =>
                    println("\n\nCancelled by user".yellow)
                    0.asLeft
                  case Completion.Fail(CompletionError.Error(msg)) =>
                    System.err.println(s"Error: $msg")
                    1.asLeft
                }
              }
              result match {
                case Left(code) => sys.exit(code)
                case Right(v) => v
              }
            }

            if selectedSkills.isEmpty then println("No skills selected.".yellow)
            else {
              // Step 4: Pick target location
              val targetLocations = {
                val options = List("global", "project", "both")
                aiskills.cli.SigintHandler.install()
                val result  = Prompts.sync.use { prompts =>
                  prompts.singleChoice("Select target location", options) match {
                    case Completion.Finished(selected) =>
                      selected match {
                        case "project" => List(SkillLocation.Project).asRight
                        case "global" => List(SkillLocation.Global).asRight
                        case _ => List(SkillLocation.Global, SkillLocation.Project).asRight
                      }
                    case Completion.Fail(CompletionError.Interrupted) =>
                      println("\n\nCancelled by user".yellow)
                      0.asLeft
                    case Completion.Fail(CompletionError.Error(msg)) =>
                      System.err.println(s"Error: $msg")
                      1.asLeft
                  }
                }
                result match {
                  case Left(code) => sys.exit(code)
                  case Right(v) => v
                }
              }

              // Step 5: Pick target agents
              val targetAgents = Agent.all.filterNot(_ === from)
              val targetLabels = targetAgents.map(InteractiveHelper.targetAgentLabel)

              val selectedTargets = {
                aiskills.cli.SigintHandler.install()
                val result = Prompts.sync.use { prompts =>
                  prompts.run(
                    CliDefaults.mandatoryMultiChoiceNoneSelected("Select target agent(s)", targetLabels)
                  ) match {
                    case Completion.Finished(selectedLabels) =>
                      InteractiveHelper.selectAgentsByLabels(targetAgents, selectedLabels).asRight
                    case Completion.Fail(CompletionError.Interrupted) =>
                      println("\n\nCancelled by user".yellow)
                      0.asLeft
                    case Completion.Fail(CompletionError.Error(msg)) =>
                      System.err.println(s"Error: $msg")
                      1.asLeft
                  }
                }
                result match {
                  case Left(code) => sys.exit(code)
                  case Right(v) => v
                }
              }

              if selectedTargets.isEmpty then println("No target agents selected.".yellow)
              else
                syncToTargets(selectedTargets, from, targetLocations) { (target, locations) =>
                  syncSelectedSkillsWithLocations(selectedSkills, from, target, sourceLocation, locations, yes)
                }
            }
        }
      }
    }
  }
}
