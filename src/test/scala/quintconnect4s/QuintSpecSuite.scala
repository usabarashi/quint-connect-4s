package quintconnect4s

import java.nio.file.Paths

class QuintSpecSuite extends munit.FunSuite:

  // The directory name contains a space on purpose: it must stay a single argv token.
  private val outDir   = Paths.get("target/out dir")
  private val launcher = List("npx", "--no-install", "quint")

  private def flag(argv: List[String], name: String): Option[String] =
    argv.sliding(2).collectFirst { case List(`name`, value) => value }

  test("Run defaults to 100 samples, requested twice") {
    val argv = QuintSpec.Run("spec.qnt").command("42", outDir, launcher)

    assertEquals(argv.take(launcher.size), launcher)
    assertEquals(argv.slice(launcher.size, launcher.size + 2), List("run", "spec.qnt"))
    assertEquals(flag(argv, "--max-samples"), Some("100"))
    assertEquals(flag(argv, "--n-traces"), Some("100"))
    assertEquals(flag(argv, "--seed"), Some("42"))
    assertEquals(flag(argv, "--out-itf"), Some(outDir.resolve("run_{seq}.itf.json").toString))
    assertEquals(flag(argv, "--verbosity"), Some("0"))
    assert(argv.contains("--mbt"))
    assertEquals(flag(argv, "--main"), None)
    assertEquals(flag(argv, "--max-steps"), None)
    assertEquals(flag(argv, "--backend"), None)
  }

  test("Run passes every configured option") {
    val spec = QuintSpec.Run(
      "spec.qnt",
      main = Some("simulation"),
      init = Some("start"),
      step = Some("next"),
      maxSamples = Some(7),
      maxSteps = Some(12),
      backend = Some("typescript")
    )
    val argv = spec.command("99", outDir, List("quint"))

    assertEquals(flag(argv, "--max-samples"), Some("7"))
    assertEquals(flag(argv, "--n-traces"), Some("7"))
    assertEquals(flag(argv, "--main"), Some("simulation"))
    assertEquals(flag(argv, "--init"), Some("start"))
    assertEquals(flag(argv, "--step"), Some("next"))
    assertEquals(flag(argv, "--max-steps"), Some("12"))
    assertEquals(flag(argv, "--backend"), Some("typescript"))
    assertEquals(argv.slice(1, 3), List("run", "spec.qnt"))
  }

  test("Test keeps the default sample count and never asks for n-traces") {
    val argv = QuintSpec.Test("spec.qnt", test = "happy").command("7", outDir, launcher)

    assertEquals(argv.take(launcher.size), launcher)
    assertEquals(argv.slice(launcher.size, launcher.size + 2), List("test", "spec.qnt"))
    assertEquals(flag(argv, "--match"), Some("^happy$"))
    assertEquals(flag(argv, "--max-samples"), Some("100"))
    assertEquals(flag(argv, "--out-itf"), Some(outDir.resolve("test_{seq}.itf.json").toString))
    assertEquals(flag(argv, "--n-traces"), None)
    assert(!argv.contains("--mbt"))
    assertEquals(flag(argv, "--seed"), Some("7"))
  }

  test("Test escapes regex metacharacters in the test name") {
    val argv = QuintSpec.Test("spec.qnt", test = "a|b.c").command("1", outDir, List("quint"))
    assertEquals(flag(argv, "--match"), Some("^a\\|b\\.c$"))
  }

  test("Test passes every configured option") {
    val spec = QuintSpec.Test("spec.qnt", test = "happy", main = Some("tests"), maxSamples = Some(3), backend = Some("rust"))
    val argv = spec.command("5", outDir, List("quint"))

    assertEquals(flag(argv, "--max-samples"), Some("3"))
    assertEquals(flag(argv, "--main"), Some("tests"))
    assertEquals(flag(argv, "--backend"), Some("rust"))
  }

  test("traces follows maxSamples") {
    assertEquals(QuintSpec.Run("s.qnt").traces, 100)
    assertEquals(QuintSpec.Run("s.qnt", maxSamples = Some(1)).traces, 1)
    assertEquals(QuintSpec.Test("s.qnt", "t").traces, 100)
    assertEquals(QuintSpec.Test("s.qnt", "t", maxSamples = Some(4)).traces, 4)
  }
