package apps.ul2025app124

import cs214.webapp.UserId
import java.time.LocalDateTime

/** The different views that can be sent to the client. */
enum View:
    /** The view when the game is in progress. */
    case Playing(state: PlayingView)
    /** 
     * The view when setting up the game.
     * One player sees the form, the other waits.
     */
    case CreatingGame(isGameCreator: Boolean) 
    /** The view when players are selecting dead stones at the end of the game. */
    case SelectingDeadStones(state: SelectingStonesView)
    /** The final score screen. */
    case GameFinished(state: finishedGameView)


/**
 * Represents the state of the game board and players during the playing phase.
 * @param settings The game configuration.
 * @param viewingPlayer The player viewing this state.
 * @param otherPlayer The opponent.
 * @param playerThatMustPlay The color of the player whose turn it is.
 * @param stones The current stones on the board.
 * @param lastPlayedMove The last move made.
 * @param hiddenTerritory Coordinates hidden by fog of war, if applicable.
 */
case class PlayingView(
    settings: GameSettings,
    viewingPlayer: Player,
    otherPlayer: Player,
    playerThatMustPlay: PlayerColor,
    stones: Seq[Stone],
    lastPlayedMove: Move,
    hiddenTerritory: Option[Seq[Coordinates]]
)

/**
 * Represents the state during the dead stone selection phase.
 * @param settings The game configuration.
 * @param viewingPlayer The player viewing the screen.
 * @param otherPlayer The opponent.
 * @param aliveStone Stones currently considered alive.
 * @param deadStones Stones currently considered dead.
 */
case class SelectingStonesView(
    settings: GameSettings,
    viewingPlayer: PlayerSelecting,
    otherPlayer: PlayerSelecting,
    aliveStone: Seq[Stone],
    deadStones: Seq[Stone],
)

/**
 * Represents the final scoreboard view.
 * @param settings The game configuration.
 * @param viewingPlayer Score details for the viewer.
 * @param otherPlayer Score details for the opponent.
 * @param stones The final board state.
 * @param winner The color of the winning player.
 */
case class finishedGameView(
    settings: GameSettings,
    viewingPlayer: PlayerScore,
    otherPlayer: PlayerScore,
    stones: Seq[Stone],
    winner: PlayerColor,
)

/**
 * Represents a player during the game.
 * @param userId The unique ID of the user.
 * @param capturedStones Number of stones captured by this player.
 * @param color The color of stones this player plays.
 */
// this should be renamed somtehing like PlayerPlaying, but it's used elsewhere so I don't want to
case class Player( 
    userId: UserId,
    capturedStones: Int,
    color: PlayerColor
)

/**
 * Represents a player state during the dead stone selection phase.
 * @param userId The unique ID of the user.
 * @param capturedStones Number of stones captured.
 * @param color The player's color.
 * @param hasValidated Whether the player has agreed to the current selection.
 */
case class PlayerSelecting(
    userId: UserId,
    capturedStones: Int,
    color: PlayerColor,
    hasValidated: Boolean
)

/**
 * Represents a player's final score.
 * @param userId The unique ID of the user.
 * @param capturedStones Number of stones captured.
 * @param territory Points from territory controlled.
 * @param totalScore The calculated total score.
 * @param color The player's color.
 */
case class PlayerScore(
    userId: UserId,
    capturedStones: Int,
    territory: Int,
    totalScore: Double,
    color: PlayerColor
)

/** The colors of the stones (Black or White). */
enum PlayerColor:
    case Black
    case White

    override def toString(): String = 
        this match
            case Black => "Black"
            case White => "White"

/**
 * Configuration settings for a game.
 * @param width Board width.
 * @param height Board height.
 * @param gameMode The mode of the game (Normal or FogOfWar).
 * @param komi The compensation points given to White.
 */
case class GameSettings(
    width: Int,
    height: Int,
    gameMode: GameMode,
    komi: Double,
)

/** Different game modes available. */
enum GameMode:
    case Normal
    /** Stones are only visible if they are near own stones. */
    case FogOfWar

    override def toString(): String = 
        this match
            case Normal => "Normal"
            case FogOfWar => "FogOfWar"
        

/**
 * A stone on the board.
 * @param coordinates The position of the stone.
 * @param owner The color of the stone.
 */
case class Stone(coordinates: Coordinates, owner: PlayerColor)

/** Represents the entire board as a sequence of stones. */
type BoardState = Seq[Stone]

/**
 * plotting coordinates (0,0) is top-left usually, but depends on rendering.
 * @param x The column index.
 * @param y The row index.
 */
case class Coordinates(x: Int, y: Int)

/** Represents a move a player can make. */
enum Move:
    case PlayStone(stone: Stone)
    case Pass
    case Resign
    /** Used to represent the state before any move has been made. */
    case NoMove

/** Actions available during the dead stone marking phase. */
enum MarkingMove:
    /** Mark a stone as dead/alive. */
    case markStone(stone: Stone)
    /** Agree to the current arrangement. */
    case Agree
    /** Disagree and resume play. */
    case Disagree

/** Events that trigger state transitions. */
enum Event:
    /** A regular move during gameplay. */
    case Playing(move: Move)
    /** 
     * Event when the game creation form is submitted.
     * @param penalty Handicap stones.
     * @param komi Compensation points.
     * @param gameSettings Board size and mode.
     * @param wantsToBeColor The preferred color of the creator.
     */
    case FormComplete(
        penalty: Int,
        komi: Double,
        gameSettings : GameSettings,
        wantsToBeColor: PlayerColor,
    )
    /** Event during the marking phase. */
    case markingAliveOrDead(
        move: MarkingMove
    )
    /** Request to play again after game ends. */
    case playAgain

/**
 * The global state of the application.
 * @param users The connected users.
 * @param players The two players in the game (if started).
 * @param settings The game settings (if started).
 * @param phase The current phase of the game flow.
 * @param board The current state of the board.
 */
case class State(
  users : Seq[UserId],
  
  players : Option[(Player, Player)],

  settings : Option[GameSettings],
  
  phase: GamePhase,
  board: BoardState
)

/** The different phases of the game lifecycle. */
enum GamePhase:
    /** Waiting for game settings form. */
    case BeforeGameForm
    
    /** 
     * Active gameplay phase.
     * @param lastMove The last move made.
     * @param lastState State before the last move (for Ko rule checks).
     * @param turn Whose turn it is.
     */
    case Playing(
        lastMove : Move,
        lastState : Option[BoardState],
        turn: PlayerColor
    )
    /**
     * Phase for agreeing on dead stones after both players pass.
     * @param moveAvailable Time when next marking move is allowed (cooldown).
     * @param deadCurrent Stones currently marked as dead.
     * @param agreeingPlayers Players who have agreed to current marking.
     * @param turnBeforeMarking Whose turn it was when play stopped.
     */
    case ChoosingAliveOrDead(
        moveAvailable : LocalDateTime,
        deadCurrent : Seq[Set[Stone]],
        agreeingPlayers : Seq[UserId],
        turnBeforeMarking : PlayerColor
    )
    /**
     * Game over state.
     * @param winner The color of the winner.
     * @param points The winning score.
     */
    case Endgame(
        winner : PlayerColor,
        points : Double,
    )