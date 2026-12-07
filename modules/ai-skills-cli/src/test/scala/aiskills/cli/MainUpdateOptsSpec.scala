package aiskills.cli

import aiskills.cli.commands.Update.{UpdateMode, UpdateOptions}
import aiskills.core.SkillLocation
import com.monovore.decline.{Command, Help}
import hedgehog.*
import hedgehog.runner.*

object MainUpdateOptsSpec extends Properties {

  override def tests: List[Test] = List(
    example("no flags: Normal, no names, no scope flag", testNoFlags),
    example("skill names are kept in order", testNames),
    example("--force: Force", testForceLong),
    example("-f: Force", testForceShort),
    example("-p -g: Normal, both scopes", testBothScopes),
    example("--force with a name and --global", testForceNameGlobal),
    example("an unknown flag is an error", testUnknownFlag),
    example("--overwrite-local: OverwriteLocal", testOverwriteLocal),
    example("--overwrite-local with a name and --project", testOverwriteLocalNameProject),
    example("--force wins over --overwrite-local", testForceWins),
  )

  private def testOverwriteLocal: Result =
    parse(List("--overwrite-local")) ==== Right(UpdateOptions(Nil, UpdateMode.OverwriteLocal, Set.empty))

  private def testOverwriteLocalNameProject: Result =
    parse(List("commit", "--overwrite-local", "-p")) ====
      Right(UpdateOptions(List("commit"), UpdateMode.OverwriteLocal, Set(SkillLocation.Project)))

  private def testForceWins: Result =
    Result.all(
      List(
        parse(List("--force", "--overwrite-local")) ==== Right(UpdateOptions(Nil, UpdateMode.Force, Set.empty)),
        parse(List("--overwrite-local", "-f")) ==== Right(UpdateOptions(Nil, UpdateMode.Force, Set.empty)),
      )
    )

  private def parse(args: List[String]): Either[Help, UpdateOptions] =
    Command("update", "test")(Main.updateOpts).parse(args)

  private def testNoFlags: Result =
    parse(Nil) ==== Right(UpdateOptions(Nil, UpdateMode.Normal, Set.empty))

  private def testNames: Result =
    parse(List("commit", "review-pr")) ==== Right(
      UpdateOptions(List("commit", "review-pr"), UpdateMode.Normal, Set.empty)
    )

  private def testForceLong: Result =
    parse(List("--force")) ==== Right(UpdateOptions(Nil, UpdateMode.Force, Set.empty))

  private def testForceShort: Result =
    parse(List("-f")) ==== Right(UpdateOptions(Nil, UpdateMode.Force, Set.empty))

  private def testBothScopes: Result =
    parse(List("-p", "-g")) ====
      Right(UpdateOptions(Nil, UpdateMode.Normal, Set(SkillLocation.Project, SkillLocation.Global)))

  private def testForceNameGlobal: Result =
    parse(List("--force", "commit", "--global")) ====
      Right(UpdateOptions(List("commit"), UpdateMode.Force, Set(SkillLocation.Global)))

  private def testUnknownFlag: Result =
    Result.assert(parse(List("--yes")).isLeft)
}
