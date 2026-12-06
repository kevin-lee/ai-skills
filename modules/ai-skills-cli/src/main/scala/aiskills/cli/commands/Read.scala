package aiskills.cli.commands

import aiskills.cli.CliDefaults
import aiskills.core.utils.{Dirs, SkillGroups, SkillNames, Skills, TerminalWidth}
import aiskills.core.{Agent, ReadOptions, Skill, SkillLocation, SkillLocationInfo}
import cats.syntax.all.*
import cue4s.*
import extras.scala.io.syntax.color.*

object Read {

  private def generateSeparator(separatorChar: Char) =
    "\n" + (separatorChar.toString * TerminalWidth.getTerminalWidth()).green.bold + "\n"

  private val separator = generateSeparator('=')

  /** The skills that `read` prints, the names that are not found, and the error messages for ambiguous names. */
  final case class ReadTargets(resolved: List[Skill], missing: List[String], ambiguous: List[String])

  /** Resolve each name (`skill`, `group:skill` or `group`) in the skills of the selected agents and locations. */
  private[commands] def resolveReadTargets(names: List[String], inScope: List[Skill]): ReadTargets =
    names.foldLeft(ReadTargets(Nil, Nil, Nil)) {
      case (acc, name) =>
        SkillGroups.resolveRef(name, inScope) match {
          case Right(found) => acc.copy(resolved = acc.resolved ++ found)
          case Left(SkillGroups.SkillRefError.NotFound(_)) => acc.copy(missing = acc.missing :+ name)
          case Left(error @ SkillGroups.SkillRefError.Ambiguous(_, _)) =>
            acc.copy(ambiguous = acc.ambiguous :+ SkillGroups.renderRefError(error))
        }
    }

  /** Read skill(s) to stdout — non-interactive mode (with flags). */
  def readSkill(skillNames: List[String], options: ReadOptions): Unit = {
    val names = SkillNames.normalizeSkillNames(skillNames)
    if names.isEmpty then {
      System.err.println("Error: No skill names provided")
      sys.exit(1)
    } else {
      val locations = options.locations.toList
      val agents    = options.agent.getOrElse(Nil)

      val inScope = for {
        agent    <- agents
        location <- locations
        skill    <- Skills.findSkillsByAgent(agent, location)
      } yield skill

      val targets        = resolveReadTargets(names, inScope)
      val resolvedSkills = targets.resolved
      val missingList    = targets.missing
      val ambiguousList  = targets.ambiguous

      if ambiguousList.nonEmpty then {
        ambiguousList.foreach(message => System.err.println(s"Error: $message"))
        sys.exit(1)
      } else ()

      val resolved = resolvedSkills.map { skill =>
        val skillPath = skill.path / "SKILL.md"
        skill.qualifiedName -> SkillLocationInfo(
          path = skillPath,
          baseDir = skill.path,
          source = skill.path / os.up,
          agent = skill.agent,
          location = skill.location,
        )
      }

      if missingList.nonEmpty then {
        System.err.println(s"Error: Skill(s) not found: ${missingList.mkString(", ")}")
        System.err.println()
        System.err.println("Searched:")
        for {
          agent    <- agents
          location <- locations
        } do {
          val dir          = Dirs.getSkillsDir(agent, location)
          val scope        = location.toString.toLowerCase
          val envVarSuffix = Dirs.envVarAnnotationFor(dir).fold("")(varName => s" (from $$$varName)")
          val label        = Dirs.displayPath(dir) + envVarSuffix
          System.err.println(s"  $label ($scope, ${agent.toString})")
        }
        System.err.println()
        System.err.println("Install skills: aiskills install owner/repo")
        sys.exit(1)
      } else ()

      val resolvedList = resolved
      resolvedList.zipWithIndex.foreach {
        case ((name, skill), idx) =>
          if idx > 0 then println(separator)
          val content = os.read(skill.path)
          println(SkillDisplay.padLabel("Reading:").bold + s" ${name.blue.bold}")
          SkillDisplay.renderInfoBlock(skill.baseDir)

          println()
          println(content)
          println()
          println("Skill read:".bold + s" ${name.blue.bold}")
      }
    }
  }

  /** Interactive mode: prompt for location -> agents -> skills -> read selected. */
  def readInteractive(): Unit = {
    val allSkills = Skills.findAllSkills()

    if allSkills.isEmpty then {
      println("No skills installed.\n")
      println("Install skills:")
      println(s"  ${"aiskills install anthropics/skills".cyan}   ${"# Install from GitHub".dim}")
    } else {
      val locationsResult: Either[Int, List[SkillLocation]] =
        InteractiveHelper.reportLocationResolutionThen("Reading", InteractiveHelper.resolveLocations(allSkills)) {
          case Some(location) => List(location).asRight
          case None => InteractiveHelper.promptForScope()
        }
      locationsResult match {
        case Left(code) => sys.exit(code)
        case Right(locations) =>
          val skillsInScope = allSkills.filter(s => locations.contains(s.location))

          if skillsInScope.isEmpty then {
            val scopeLabel = locations.map(_.toString.toLowerCase).mkString(" and ")
            println(s"No skills found in $scopeLabel scope.".yellow)
          } else {
            val agentsWithCounts = Agent
              .all
              .flatMap { agent =>
                val count = skillsInScope.count(_.agent === agent)
                if count > 0 then (agent, count).some else none
              }

            val agentsResult: Either[Int, List[Agent]] =
              InteractiveHelper.reportAgentResolutionThen(
                InteractiveHelper.resolveAgents(agentsWithCounts),
                skillsInScope
              ) {
                case Some(agent) => List(agent).asRight
                case None => promptForAgents(agentsWithCounts, skillsInScope)
              }
            agentsResult match {
              case Left(code) => sys.exit(code)
              case Right(selectedAgents) =>
                if selectedAgents.isEmpty then println("No agents selected.".yellow)
                else {
                  val filtered = skillsInScope.filter(s => selectedAgents.contains(s.agent))
                  if filtered.isEmpty then println("No skills found for the selected agents.".yellow)
                  else {
                    promptForSkills(filtered) match {
                      case Left(code) => sys.exit(code)
                      case Right(selectedSkills) =>
                        if selectedSkills.isEmpty then println("No skills selected.".yellow)
                        else {
                          selectedSkills.zipWithIndex.foreach {
                            case (skill, idx) =>
                              if idx > 0 then println(separator)
                              val skillPath = skill.path / "SKILL.md"
                              val content   = os.read(skillPath)
                              println(SkillDisplay.padLabel("Reading:").bold + s" ${skill.qualifiedName.blue.bold}")
                              SkillDisplay.renderInfoBlock(skill.path)
                              println()
                              println(content)
                              println()
                              println("Skill read:".bold + s" ${skill.qualifiedName.blue.bold}")
                          }
                        }
                    }
                  }
                }
            }
          }
      }
    }
  }

  private def promptForAgents(
    agentsWithCounts: List[(Agent, Int)],
    skillsInScope: List[Skill]
  ): Either[Int, List[Agent]] = {
    val labels = agentsWithCounts.map { (agent, count) =>
      InteractiveHelper.buildAgentLabel(agent, count, skillsInScope)
    }
    aiskills.cli.SigintHandler.install()
    Prompts.sync.use { prompts =>
      prompts.run(CliDefaults.mandatoryMultiChoiceNoneSelected("Select agent(s)", labels)) match {
        case Completion.Finished(selectedLabels) =>
          val selected = agentsWithCounts
            .filter { (agent, _) =>
              selectedLabels.exists(_.contains(agent.toString))
            }
            .map { case (agent, _) => agent }
          selected.asRight
        case Completion.Fail(CompletionError.Interrupted) =>
          println("\n\nCancelled by user".yellow)
          0.asLeft
        case Completion.Fail(CompletionError.Error(msg)) =>
          System.err.println(s"Error: $msg")
          1.asLeft
      }
    }
  }

  private def promptForSkills(skills: List[Skill]): Either[Int, List[Skill]] = {
    given Ordering[SkillLocation] = SkillLocation.ordering.reverse

    val sorted = skills.sortBy(s => (s.agent.ordinal, s.location, s.name))

    val labels = sorted.map { skill =>
      val pathLabel     = Dirs.displaySkillsDir(skill.agent, skill.location)
      val locationLabel = s"(${skill.location.toString.toLowerCase}, ${skill.agent.toString}): $pathLabel"
      s"${skill.qualifiedName.padTo(25, ' ')} $locationLabel"
    }

    aiskills.cli.SigintHandler.install()
    Prompts.sync.use { prompts =>
      prompts.run(CliDefaults.mandatoryMultiChoiceNoneSelected("Select skill(s) to read", labels)) match {
        case Completion.Finished(selectedLabels) =>
          val selectedIndices = selectedLabels.flatMap { label =>
            labels.zipWithIndex.find { case (l, _) => l === label }.map { case (_, idx) => idx }
          }
          selectedIndices.map(sorted(_)).asRight
        case Completion.Fail(CompletionError.Interrupted) =>
          println("\n\nCancelled by user".yellow)
          0.asLeft
        case Completion.Fail(CompletionError.Error(msg)) =>
          System.err.println(s"Error: $msg")
          1.asLeft
      }
    }
  }
}
