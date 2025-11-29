package apps.ul2025app124

import cs214.webapp.UserId

enum View:
    case Playing(state: PlayingView) 

case class PlayingView(
    settings: GameSettings,
    viewingPlayer: Player,
    otherPlayer: Player,
    playerThatMustPlay: PlayerColor,
    stones: Seq[Stone],
    lastPlayedMove: Move,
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

    override def toString(): String = 
        this match
            case Black => "Black"
            case White => "White"

case class GameSettings(
    width: Int,
    height: Int,
    gameMode: GameMode
)

enum GameMode:
    case Normal
    case FogOfWar

    override def toString(): String = 
        this match
            case Normal => "Normal"
            case FogOfWar => "FogOfWar"
        

case class Stone(coordinates: Coordinates, owner: PlayerColor)

case class Coordinates(x: Int, y: Int)

enum Move:
    case PlayStone(stone: Stone)
    case Pass
    case Resign
    case NoMove // at beggining of game

enum Event:
    case Playing(move: Move)

case class State(
  players: Vector[UserId]
)