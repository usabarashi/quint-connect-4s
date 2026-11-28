package quintconnect4s

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class TraceFilesSuite extends munit.FunSuite:

  test("names the file when a trace cannot be read") {
    val dir = Files.createTempDirectory("quintconnect4s-test")
    try
      Files.writeString(dir.resolve("bad.itf.json"), """{"states":[{"#bigint":"abc"}]}""", StandardCharsets.UTF_8)
      val error = intercept[MbtFailure](TraceFiles.read(dir))
      assert(clue(error.getMessage).contains("bad.itf.json"))
      assert(clue(error.getMessage).contains("decimal integer"))
    finally
      Files.deleteIfExists(dir.resolve("bad.itf.json"))
      Files.deleteIfExists(dir)
  }

  test("reads states from an ITF trace") {
    val dir = Files.createTempDirectory("quintconnect4s-test")
    try
      Files.writeString(
        dir.resolve("run_0.itf.json"),
        """{"states":[{"mbt::actionTaken":"init","mbt::nondetPicks":{},"n":{"#bigint":"0"}}]}""",
        StandardCharsets.UTF_8
      )
      val traces = TraceFiles.read(dir)
      assertEquals(traces.map(_._1), List("run_0.itf.json"))
      assertEquals(traces.head._2.size, 1)
    finally
      Files.deleteIfExists(dir.resolve("run_0.itf.json"))
      Files.deleteIfExists(dir)
  }
