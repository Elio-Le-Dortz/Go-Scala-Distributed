package apps.ul2025app124

import cs214.webapp.UserId

enum View:
    case Playing

case class Playing(
    settings: GameSettings,
    viewingPlayer: Player,
    otherPlayer: Player,
    playerThatMustPlay: PlayerColor,
    stones: Seq[Stone],
    hiddenTerritory: Option[Seq[Coordinates]]
)

case class Player(
    userId: UserId,
    capturedStones: Int,
    color: PlayerColor
)

enum PlayerColor:
    case Black
    case White

case class GameSettings(
    width: Int,
    height: Int,
    gameMode: GameMode
)

enum GameMode:
    case Normal
    case FogOfWar

case class Stone(coodinates: Coordinates, owner: PlayerColor)

case class Coordinates(x: Int, y: Int)

enum Event:
    case Move(coordinates: Coordinates, color: PlayerColor)
    case Pass
    case Resign

case class State(
  players: Vector[UserId]
)