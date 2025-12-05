package apps.ul2025app124

import cs214.webapp.UserId
import java.time.LocalDateTime

enum View:
    case Playing(state: PlayingView)
    // one of the player will see the form
    // and the other will see a message saying "waiting for game creation" or something
    case CreatingGame(isGameCreator: Boolean) 
    case SelectingDeadStones(state: SelectingStonesView)
    case GameFinished(state: finishedGameView)


case class PlayingView(
    settings: GameSettings,
    viewingPlayer: Player,
    otherPlayer: Player,
    playerThatMustPlay: PlayerColor,
    stones: Seq[Stone],
    lastPlayedMove: Move,
    hiddenTerritory: Option[Seq[Coordinates]]
)

case class SelectingStonesView(
    settings: GameSettings,
    viewingPlayer: PlayerSelecting,
    otherPlayer: PlayerSelecting,
    aliveStone: Seq[Stone],
    deadStones: Seq[Stone],
)

case class finishedGameView(
    settings: GameSettings,
    viewingPlayer: PlayerScore,
    otherPlayer: PlayerScore,
    stones: Seq[Stone],
    winner: PlayerColor,
)

// this should be renamed somtehing like PlayerPlaying, but it's used elsewhere so I don't want to
case class Player( 
    userId: UserId,
    capturedStones: Int,
    color: PlayerColor
)

case class PlayerSelecting(
    userId: UserId,
    capturedStones: Int,
    color: PlayerColor,
    hasValidated: Boolean
)

case class PlayerScore(
    userId: UserId,
    capturedStones: Int,
    territory: Int,
    totalScore: Double,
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
    gameMode: GameMode,
    komi: Double,
)

enum GameMode:
    case Normal
    case FogOfWar

    override def toString(): String = 
        this match
            case Normal => "Normal"
            case FogOfWar => "FogOfWar"
        

case class Stone(coordinates: Coordinates, owner: PlayerColor)

type BoardState = Seq[Stone]

case class Coordinates(x: Int, y: Int)

enum Move:
    case PlayStone(stone: Stone)
    case Pass
    case Resign
    case NoMove // at beggining of game

enum MarkingMove:
    case markStone(stone: Stone)
    case Agree
    case Disagree

enum Event:
    case Playing(move: Move)
    case FormComplete(
        penalty: Int,
        komi: Double,
        gameSettings : GameSettings,
        wantsToBeColor: PlayerColor,
    )
    case markingAliveOrDead(
        move: MarkingMove
    )
    case playAgain

case class State(
  users : Seq[UserId],
  
  players : Option[(Player, Player)],

  settings : Option[GameSettings],
  
  phase: GamePhase,
  board: BoardState
)

enum GamePhase:
    case BeforeGameForm
    
    case Playing(
        lastMove : Move,
        lastState : Option[BoardState],
        
        turn: PlayerColor
    )
    case ChoosingAliveOrDead(
        moveAvailable : LocalDateTime,
        deadCurrent : Seq[Set[Stone]],
        agreeingPlayers : Seq[UserId],
        turnBeforeMarking : PlayerColor
    )
    case Endgame(
        winner : PlayerColor,
        points : Double,
    )