package aiskills.cli.commands

import aiskills.cli.CliDefaults
import aiskills.core.utils.{AgentsMd, Dirs, SkillGroups, Skills}
import aiskills.core.{Agent, RemoveOptions, Skill, SkillLocation, given}
import cats.syntax.all.*
import cue4s.*
import extras.scala.io.syntax.color.*

object Remove {

  /** Interactively manage (remove) installed skills via multi-select prompt. */
  def removeInteractive(): Unit = {
    val allSkills = Skills.findAllSkills()

    if allSkills.isEmpty then println("No skills installed.")
    else {
      val locationsResult: Either[Int, List[SkillLocation]] =
        InteractiveHelper.reportLocationResolutionThen("Removing", InteractiveHelper.resolveLocations(allSkills)) {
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
            val agentsWithCounts = Agent.all.flatMap { agent =>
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
                    promptForSkillsAndRemove(filtered) match {
                      case Left(code) => sys.exit(code)
                      case Right(()) => ()
                    }
                  }
                }
            }
          }
      }
    }
  }

  private def promptForSkillsAndRemove(skills: List[Skill]): Either[Int, Unit] = {
    given Ordering[SkillLocation] = SkillLocation.ordering.reverse

    val sorted = skills.sortBy(s => (s.agent.ordinal, s.location, s.name))

    val labels = sorted.map { skill =>
      val pathLabel     = Dirs.displaySkillsDir(skill.agent, skill.location)
      val locationLabel = s"(${skill.location.toString.toLowerCase}, ${skill.agent.toString}): $pathLabel"
      s"${skill.qualifiedName.padTo(25, ' ')} $locationLabel"
    }

    aiskills.cli.SigintHandler.install()
    Prompts.sync.use { prompts =>
      prompts.run(CliDefaults.mandatoryMultiChoiceNoneSelected("Select skills to remove", labels)) match {
        case Completion.Finished(selectedLabels) =>
          val selectedIndices = selectedLabels.flatMap { label =>
            labels.zipWithIndex.find { case (l, _) => l === label }.map { case (_, idx) => idx }
          }
          val selectedSkills  = selectedIndices.map(sorted(_))
          confirmRemoval(selectedSkills) match {
            case Right(true) =>
              selectedSkills.foreach { skill =>
                mixedFolderError(skill) match {
                  case Some(message) => System.err.println(s"Error: $message".red)
                  case None =>
                    removeSkillFiles(skill)
                    val pathLabel = Dirs.displaySkillsDir(skill.agent, skill.location)
                    println(
                      s"\u2705 Removed: ${skill.qualifiedName} (${skill.location.toString.toLowerCase}, ${skill.agent.toString}): $pathLabel".green
                    )
                }
              }

              val agentLocationPairs = selectedSkills.map(s => (s.agent, s.location)).distinct
              agentLocationPairs.foreach { case (agent, location) => AgentsMd.updateAgentsMdForAgent(agent, location) }

              println(s"\n\u2705 Removed ${selectedIndices.length} skill(s)".green)
              ().asRight
            case Right(false) =>
              println("Cancelled.".yellow)
              ().asRight
            case Left(code) =>
              code.asLeft
          }

        case Completion.Fail(CompletionError.Interrupted) =>
          println("\n\nCancelled by user".yellow)
          0.asLeft

        case Completion.Fail(CompletionError.Error(msg)) =>
          System.err.println(s"Error: $msg")
          1.asLeft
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

  private[commands] def confirmRemoval(skills: List[Skill]): Either[Int, Boolean] = {
    println(s"\nThe following skill(s) will be removed:")
    skills.foreach { skill =>
      val pathLabel     = Dirs.displaySkillsDir(skill.agent, skill.location)
      val locationColor =
        if skill.location === SkillLocation.Project then skill.location.toString.toLowerCase.blue
        else skill.location.toString.toLowerCase.yellow
      println(s"  - ${skill.qualifiedName.bold} ($locationColor, ${skill.agent.toString.cyan.bold}): ${pathLabel.dim}")
    }
    println()
    aiskills.cli.SigintHandler.install()
    Prompts.sync.use { prompts =>
      prompts.confirm("Are you sure?", default = false) match {
        case Completion.Finished(confirmed) =>
          confirmed.asRight
        case Completion.Fail(CompletionError.Interrupted) =>
          println("\n\nCancelled by user".yellow)
          0.asLeft
        case Completion.Fail(CompletionError.Error(msg)) =>
          System.err.println(s"Error: $msg")
          1.asLeft
      }
    }
  }

  /** Why a skill cannot be removed: a flat skill whose folder also holds a group (an older aiskills build made such
    * folders). Removing the folder would also remove the group.
    */
  private[commands] def mixedFolderError(skill: Skill): Option[String] =
    if skill.group.isEmpty && SkillGroups.isGroupFolder(skill.path)
    then s"Skill '${skill.name}' is in ${Dirs.displayPath(skill.path)}, which also holds the group '${skill.name}'. Remove it by hand.".some
    else none[String]

  /** Remove a skill folder. For a skill in a group folder (`<skills>/<group>/skills/<skill>`), also remove the
    * group folder when no skill is left in it.
    */
  private[commands] def removeSkillFiles(skill: Skill): Unit = {
    os.remove.all(skill.path)
    val skillsDir = Dirs.getSkillsDir(skill.agent, skill.location)
    skill.group.foreach { group =>
      if skill.path / os.up / os.up / os.up === skillsDir then SkillGroups.removeGroupIfEmpty(skillsDir, group)
      else ()
    }
  }

  /** What `remove <name>` does for the targets, decided without side effects. */
  enum RemovalPlan {
    case Ambiguous(message: String)
    case NotFound(targets: List[(Agent, SkillLocation)])
    case Remove(
      skills: List[Skill],
      refused: List[String],
      notFound: List[(Agent, SkillLocation)],
    )
  }

  /** Decide what to remove from the lookup result of each target. */
  private[commands] def planRemoval(
    results: List[((Agent, SkillLocation), Either[SkillGroups.SkillRefError, List[Skill]])]
  ): RemovalPlan =
    results.collectFirst { case (_, Left(error @ SkillGroups.SkillRefError.Ambiguous(_, _))) => error } match {
      case Some(error) => RemovalPlan.Ambiguous(SkillGroups.renderRefError(error))
      case None =>
        val found    = results.collect { case (_, Right(skills)) => skills }.flatten.distinctBy(_.path)
        val notFound = results.collect { case (target, Left(_)) => target }
        if found.isEmpty then RemovalPlan.NotFound(notFound)
        else {
          val (refused, removable) = found.partitionMap(skill => mixedFolderError(skill).toLeft(skill))
          RemovalPlan.Remove(removable, refused, notFound)
        }
    }

  /** Remove a skill by name (`skill`, `group:skill`, or `group` for all its skills) from the specified agent(s) and
    * location(s).
    */
  def removeSkill(skillName: String, options: RemoveOptions): Unit = {
    val locations: List[SkillLocation] = options.locations.toList

    val agents = options.agent.getOrElse(Nil)

    val targets = for {
      agent    <- agents
      location <- locations
    } yield (agent, location)

    val results = targets.map {
      case (agent, location) =>
        (agent, location) -> SkillGroups.resolveRef(skillName, Skills.findSkillsByAgent(agent, location))
    }

    planRemoval(results) match {
      case RemovalPlan.Ambiguous(message) =>
        System.err.println(s"Error: $message")
        sys.exit(1)

      case RemovalPlan.NotFound(notFoundResult) =>
        val targetDescs = notFoundResult
          .map { (agent, location) =>
            s"${location.toString.toLowerCase}/${agent.toString}"
          }
          .mkString(", ")
        System.err.println(s"Error: Skill '$skillName' not found in: $targetDescs")
        sys.exit(1)

      case RemovalPlan.Remove(foundSkills, refused, notFoundResult) =>
        refused.foreach(message => System.err.println(s"Error: $message".red))

        val confirmed =
          if foundSkills.isEmpty then false
          else if options.yes then true
          else {
            confirmRemoval(foundSkills) match {
              case Right(c) => c
              case Left(code) => sys.exit(code)
            }
          }

        if confirmed then {
          foundSkills.foreach { skill =>
            removeSkillFiles(skill)
            val pathLabel = Dirs.displaySkillsDir(skill.agent, skill.location)
            println(
              s"\u2705 Removed: ${skill.qualifiedName} (${skill.location.toString.toLowerCase}, ${skill.agent.toString}): $pathLabel".green
            )
          }

          val agentLocationPairs = foundSkills.map(s => (s.agent, s.location)).distinct
          agentLocationPairs.foreach { case (agent, location) => AgentsMd.updateAgentsMdForAgent(agent, location) }

          notFoundResult.foreach {
            case (agent, location) =>
              val pathLabel = Dirs.displaySkillsDir(agent, location)
              System
                .err
                .println(
                  s"Warning: Skill '$skillName' not found in ${location.toString.toLowerCase}/${agent.toString}: $pathLabel"
                )
          }
        } else if foundSkills.nonEmpty then println("Cancelled.".yellow)
        else ()
    }
  }
}
