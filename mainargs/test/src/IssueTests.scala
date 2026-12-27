package mainargs
import utest._

object IssueTests extends TestSuite {

  object Main {
    @main
    def mycmd(@arg(name = "the-flag") f: mainargs.Flag = mainargs.Flag(false),
              @arg str: String = "s",
              args: Leftover[String]) = {
      (f.value, str, args.value)
    }
  }

  object MultilineDocs {
    @main(doc = "Read a file.\n\nSteps:\n  1. Open\n  2. Read")
    def read(@arg(doc = "Input file:\n  | relative path") file: String) = file
  }

  object Subcommands {
    @main(doc = "Items:\n  | one\n  | two")
    def list() = ()
    @main def count() = 2
  }

  val tests = Tests {
    test("issue183") {
      val parser = ParserForMethods(MultilineDocs)
      def help(newLine: Boolean) = parser.helpText(docsOnNewLine = newLine).linesIterator.toList
      test("command and argument descriptions") {
        val lines = help(false)
        lines.take(6) ==> List("read", "Read a file.", "", "Steps:", "  1. Open", "  2. Read")
        lines.drop(6) ==> List("  --file <str>  Input file:", "                  | relative path")
        help(true).takeRight(2) ==> List("        Input file:", "          | relative path")
      }
      test("literal pipes in subcommand and error help") {
        val commands = ParserForMethods(Subcommands).helpText().linesIterator.toList
        assert(commands.containsSlice(List("  Items:", "    | one", "    | two")))
        val message = parser.runEither(Seq.empty).fold(identity, _ => "")
        assert(message.linesIterator.contains("                  | relative path"))
      }
      test("wrap each indented line to the available width") {
        val wrapped = Renderer.softWrap("one  two\r\n  three four\n\n  five", 3, 9)
        wrapped.linesIterator.toList ==> List("one two", "     three", "     four", "", "     five")
      }
      test("blank documentation") {
        Renderer.softWrap("   ", 3, 9) ==> ""
      }
    }
    test("issue60") {
      test {
        val parsed = Parser(Main)
          .runEither(Seq("--str", "str", "a", "b", "c", "d"), allowPositional = true)

        assert(parsed == Right((false, "str", List("a", "b", "c", "d"))))
      }
      test {
        val parsed = Parser(Main)
          .runEither(Seq("a", "b", "c", "d"), allowPositional = true)

        assert(parsed == Right((false, "a", List("b", "c", "d"))))
      }
    }
  }
}
