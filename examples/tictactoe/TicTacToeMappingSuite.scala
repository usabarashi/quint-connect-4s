package tictactoe

import quintconnect4s.*

/** Pins the coordinate mapping without relying on MBT replay, which cannot see a paired transpose. */
class TicTacToeMappingSuite extends munit.FunSuite:

  private def position(x: Int, y: Int): ItfValue =
    ItfValue.Tuple(List(ItfValue.Num(BigInt(x)), ItfValue.Num(BigInt(y))))

  private def step(driver: TicTacToeDriver, action: String, picks: (String, ItfValue)*): Unit =
    driver.step(new Step(action, new Picks(picks.toMap), ItfValue.Rec(Map.empty)))

  test("writes Quint (x, y) into the implementation cell (y - 1, x - 1)") {
    val game   = new TicTacToe
    val driver = new TicTacToeDriver(game)
    step(driver, "init")
    step(driver, "MoveX", "corner" -> position(1, 1))
    step(driver, "MoveO", "coordinate" -> position(3, 1))

    // The raw board, independent of the driver's projection: (x, y) = (3, 1) -> (row, column) = (0, 2).
    assertEquals(game.cell(0, 2), Some(Player.O))
    assertEquals(game.cell(2, 0), None)
    assertEquals(game.cell(0, 0), Some(Player.X))

    val state = driver.state
    assertEquals(state.board(3)(1), Square.Occupied(Player.O))
    assertEquals(state.board(1)(3), Square.Empty)
    assertEquals(state.board(1)(1), Square.Occupied(Player.X))
    assertEquals(state.nextTurn, Player.X)
  }

  test("fails instead of falling back to the centre when a pick is malformed") {
    val driver = new TicTacToeDriver
    step(driver, "init")

    val malformed = new Step(
      "MoveX",
      new Picks(Map("corner" -> ItfValue.Str("not a position"))),
      ItfValue.Rec(Map.empty)
    )
    intercept[MbtFailure](driver.step(malformed))
  }
