package apps.ul2025app124
import cs214.webapp.utils.WebappSuite
import Move.*
import PlayerColor.*
import GameMode.* 
import PlayingView.*
import apps.ul2025app124.Event.markingAliveOrDead
import apps.ul2025app124.MarkingMove.markStone
import apps.ul2025app124.Event.FormComplete


val stone1 = Stone(Coordinates(32, -4), Black)
val stone2 = Stone(Coordinates(0, 12),White)
val stone3 = Stone(Coordinates(13, 0), Black)
val stone4 = Stone(Coordinates(1,1), White)
val defaultSettings = GameSettings(9,9, Normal, 0)
val weirdSettings = GameSettings(2, 21, FogOfWar, 14)
val player1 = Player("BobWillTryToPlayGreat", 21, Black)
val player2 = Player("AliceIsEnjoyingTheMoment", 10, White)
val firstHidden = None
val secondHidden = Some(Seq(Coordinates(3,3), Coordinates(4,8), Coordinates(9,1), Coordinates(22,10), Coordinates(0,1), Coordinates(9,7)))
val someEvents = List(Pass, Resign, NoMove, PlayStone(stone1), PlayStone(stone2))
val otherEvents = List(Event.playAgain, markingAliveOrDead(MarkingMove.markStone(stone3)), 
markingAliveOrDead(MarkingMove.Agree), markingAliveOrDead(MarkingMove.Disagree),
FormComplete(21, 32.1, weirdSettings, Black))

val finishedView =
    View.GameFinished(
      finishedGameView(
        weirdSettings,
        PlayerScore("P1", 12, 30, 42, Black),
        PlayerScore("P2", 14, 22, 36, White),
        Seq(stone1, stone2, stone3),
        Black
      )
    )
val selectView1 =
    View.SelectingDeadStones(
      SelectingStonesView(
        defaultSettings,
        PlayerSelecting("U1", 3, Black, false),
        PlayerSelecting("U2", 5, White, true),
        Seq(stone1, stone2),
        Seq(stone3)
      )
    )

val selectView2 =
    View.SelectingDeadStones(
      SelectingStonesView(
        weirdSettings,
        PlayerSelecting("X", 0, White, true),
        PlayerSelecting("Y", 2, Black, true),
        Seq(stone4),
        Seq()
      )
    )

val someViews = List(finishedView,
    View.CreatingGame(true),
    View.CreatingGame(false),
    selectView1,
    //selectView2,
    View.Playing(PlayingView(defaultSettings,
    player1, 
    player2, 
    White,
    Seq(stone1,stone2,stone3,stone4), 
    PlayStone(stone3), 
    firstHidden)), 
    View.Playing(PlayingView(weirdSettings, player2, player1, Black, Seq(stone1,stone3,stone4), Resign, secondHidden)))

class Tests extends WebappSuite[Event, State, View]:

    val sm = Logic()


    test("Event wire test"):
        for event <- someEvents do
            Event.Playing(event).testEventWire
        
        for other <- otherEvents do
            other.testEventWire

    test("View wire test"):
        for view <- someViews do
            view.testViewWire
