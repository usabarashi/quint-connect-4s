// Port of quint-connect's tictactoe example (Apache-2.0, Copyright Informal Systems Inc.).
package tictactoe

import quintconnect4s.*

enum Player derives Decoder:
  case X, O

enum Square derives Decoder:
  case Occupied(player: Player)
  case Empty

/** A 1-based (row, column) coordinate, as Quint sees the board. */
type Position = (Int, Int)

/** What the driver needs from the implementation under test. */
trait Game:
  def nextTurn: Player
  def reset(): Unit
  def cell(row: Int, col: Int): Option[Player]
  def moveTo(position: Position, player: Player): Unit

/** The implementation under test. It knows nothing about Quint. */
final class TicTacToe extends Game:
  private val cells: Array[Array[Option[Player]]] = Array.fill(3, 3)(None)
  private var turn: Player                          = Player.X

  def nextTurn: Player = turn

  def reset(): Unit =
    for
      row <- 0 until 3
      col <- 0 until 3
    do cells(row)(col) = None
    turn = Player.X

  def cell(row: Int, col: Int): Option[Player] = cells(row)(col)

  def moveTo(position: Position, player: Player): Unit =
    require(turn == player, s"$player is out of turn, expected $turn")
    val (row, col) = position
    require(cells(row)(col).isEmpty, s"cell $position is already occupied")
    cells(row)(col) = Some(player)
    turn = if player == Player.X then Player.O else Player.X

/** The specification's vocabulary. `#meta`, `mbt::actionTaken` and `mbt::nondetPicks` are ignored. */
final case class GameState(board: Map[Int, Map[Int, Square]], nextTurn: Player) derives Decoder

final class TicTacToeDriver(game: Game = new TicTacToe) extends Driver[GameState]:

  def state: GameState =
    val board = (1 to 3).map { x =>
      x -> (1 to 3).map { y =>
        y -> game.cell(y - 1, x - 1).fold[Square](Square.Empty)(player => Square.Occupied(player))
      }.toMap
    }.toMap
    GameState(board, game.nextTurn)

  def step(step: Step): Unit = step.actionTaken match
    case "init" => game.reset()
    case "MoveX" =>
      step.opt[Position]("corner").orElse(step.opt[Position]("coordinate")) match
        case Some(position) => game.moveTo(toGamePosition(position), Player.X)
        // `TakeCenter` is the only `MoveX` branch with no nondet choice, so no picks means centre
        // (upstream plays (1, 1), which collides with the opening corner move).
        case None => game.moveTo(toGamePosition((2, 2)), Player.X)
    case "MoveO" =>
      game.moveTo(toGamePosition(step.param[Position]("coordinate")), Player.O)
    case "stuttered" => ()
    case _           => throw step.unknownAction

  /** Quint coordinates are 1-based and (x, y); the implementation indexes (row, column) from 0. */
  private def toGamePosition(position: Position): Position =
    val (x, y) = position
    (y - 1, x - 1)

/** Plays the same moves but never hands the turn over, so MBT must catch the divergence. */
final class ForgettingTurnGame extends Game:
  private val cells: Array[Array[Option[Player]]] = Array.fill(3, 3)(None)

  def nextTurn: Player = Player.X

  def reset(): Unit =
    for
      row <- 0 until 3
      col <- 0 until 3
    do cells(row)(col) = None

  def cell(row: Int, col: Int): Option[Player] = cells(row)(col)

  def moveTo(position: Position, player: Player): Unit =
    val (row, col) = position
    cells(row)(col) = Some(player)
