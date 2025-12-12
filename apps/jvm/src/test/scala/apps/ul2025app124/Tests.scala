package apps.ul2025app124
import cs214.webapp.utils.WebappSuite
import Move.*
import PlayerColor.*
import GameMode.* 
import PlayingView.*
import apps.ul2025app124.Event.markingAliveOrDead
import apps.ul2025app124.MarkingMove.markStone
import apps.ul2025app124.Event.FormComplete
import cs214.webapp.Action
import scala.util.Try
import cs214.webapp.UserId
import scala.util.Success
import scala.util.Failure


val stone1 = Stone(Coordinates(32, -4), Black)
val stone2 = Stone(Coordinates(0, 12),White)
val stone3 = Stone(Coordinates(13, 0), Black)
val stone4 = Stone(Coordinates(1,1), White)
val defaultSettings = GameSettings(9,9, Normal, 6.5)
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


/**
 * Shorthand to create Coordinates.
 * @param x The X coordinate.
 * @param y The Y coordinate.
 * @return A Coordinates object.
 */
def C(x: Int, y: Int) = Coordinates(x, y)

/**
 * Shorthand to create a Stone.
 * @param x The X coordinate.
 * @param y The Y coordinate.
 * @param color The owner's color.
 * @return A Stone object.
 */
def S(x: Int, y: Int, color: PlayerColor) = Stone(C(x, y), color)

/**
 * Extracts the State from a successful transition Result containing a Render action.
 * Throws if the result is not a Render action.
 *
 * @param res The Try result from a transition.
 * @return The State object inside the Render action.
 */
def nextState(res: Try[Seq[Action[State]]]): State = 
    res.get.collectFirst { case Action.Render(st) => st }.get

/**
 * Asserts that a transition result contains an Alert action with a specific message fragment.
 *
 * @param res The Try result from a transition.
 * @param fragment The string fragment expected to be in the alert message.
 */
def expectAlert(res: Try[Seq[Action[State]]], fragment: String): Unit =
    val alert = res.get.collectFirst { case Action.Alert(msg) => msg }
    assert(alert.isDefined, s"Expected an Alert containing '$fragment', but got none.")
    assert(alert.get.contains(fragment), s"Expected Alert '$fragment', got '${alert.get}'")



/**
 * The main test suite for the Go application.
 * Verifies Wire formats, Game Rules (GoRules), and State Machine transitions.
 */
class Tests extends WebappSuite[Event, State, View]:
  val sm = Logic()

  /**
   * Helper method to perform a state transition and automatically extract the resulting State.
   * Fails the test if the transition returns a Failure or doesn't produce a Render action.
   *
   * @param state The current state.
   * @param user The user triggering the event.
   * @param event The event to apply.
   * @return The new State.
   */
  def transition(state: State, user: UserId, event: Event): State = { 
  sm.transition(state)(user, event) match
    case Success(actions) => 
      actions.collectFirst { case Action.Render(s) => s }
              .getOrElse(fail("Transition succeeded but produced no Render action"))
    case Failure(e) => fail(s"Transition failed with exception: ${e.getMessage}") }

    /**
   * Verifies that all sample Events can be encoded and decoded back to the original object
   * without data loss.
   */
    test("Event wire test"):
        for event <- someEvents do
            Event.Playing(event).testEventWire
        
        for other <- otherEvents do
            other.testEventWire

    /**
   * Verifies that all sample Views can be encoded and decoded back to the original object
   * without data loss.
   */
    test("View wire test"):
        for view <- someViews do
            view.testViewWire
    
    /**
   * Tests the logic for detecting connected chains of stones.
   * Verifies that connected stones of the same color are identified as a single group.
   */
    test("GoRules: Chain detection"):
      val board = Seq(S(0,0,Black), S(1,0,Black), S(1,1,Black), S(5,5,White))
      val chain = GoRules.getChainFromStone(S(0,0,Black), board)
    
      assert(chain.size == 3, "Should identify 3 connected black stones")
      assert(chain.contains(S(1,1,Black)))
      assert(!chain.contains(S(5,5,White)))

    /**
   * Tests the logic for determining liberties and life/death status.
   * Verifies that a stone with adjacent empty points is alive, and a surrounded stone is dead.
   */
    test("GoRules: Liberties and Life/Dead check"):
      val board1 = Seq(S(5,5, Black))
      assert(!GoRules.isDead(Set(S(5,5,Black)), board1, defaultSettings), "Stone with open liberties should be alive")
      val board2 = Seq(S(0,0, White), S(0,1, Black), S(1,0, Black))
      assert(GoRules.isDead(Set(S(0,0,White)), board2, defaultSettings), "Corner stone surrounded should be dead")

    /**
   * Tests that a chain of stones shares liberties.
   * A chain is only dead if ALL stones in the chain are surrounded.
   */
    test("GoRules: Chain detection and Liberties"):
      val board = Seq(S(0,0,Black), S(1,0,Black), S(0,1,Black))
      val chain = GoRules.getChainFromStone(S(0,0,Black), board)
      assert(chain.size == 3)
      val settings = GameSettings(9,9,Normal,0)
      assert(!GoRules.isDead(chain, board, settings), "Chain has liberties at (1,1) etc")
    
      val whiteWall = Seq(S(2,0,White), S(1,1,White), S(0,2,White))
      val board2 = board ++ whiteWall
      assert(GoRules.isDead(chain, board2, settings), "Chain should be dead now")

    /**
   * Tests the mechanic of capturing opponent stones.
   * Verifies that placing a stone that removes the last liberty of an opponent's group captures it.
   */
    test("GoRules: Capturing stones"):
      val startBoard = Seq(
        S(1,0, Black),
        S(0,1, Black), S(1,1, White),
        S(1,2, Black)
      )
      val moveStone = S(2,1, Black)
      val result = GoRules.playStone(startBoard, moveStone, defaultSettings)
      assert(result.isDefined)
      val (newBoard, captured) = result.get
      assert(captured == 1, "Should capture 1 stone")
      assert(!newBoard.contains(S(1,1,White)), "White stone should be removed")
      assert(newBoard.contains(moveStone), "New stone should be present")

    /**
   * Tests the suicide rule.
   * A player cannot place a stone that would immediately have no liberties, unless it captures opponent stones.
   */
    test("GoRules: Suicide Rule"):
      val board = Seq(
        S(1,0, Black),
        S(0,1, Black), S(2,1, Black),
        S(1,2, Black)
      )
      val suicideMove = S(1,1, White)
      val result = GoRules.playStone(board, suicideMove, defaultSettings)
      
      assert(result.isEmpty, "Suicide move should return None")

    /**
   * Tests the exception to the suicide rule.
   * If a "suicide" move captures opponent stones, it clears space and gains liberties, making it valid.
   */
    test("GoRules: Valid Suicide (when Suiciding gives liberty)"):
      val board = Seq(
      S(0, 1, White), 
      S(1, 0, White),
      S(0, 2, Black),
      S(1, 1, Black),
      S(2, 0, Black) )
      val killerMove = S(0, 0, Black)
      val result = GoRules.playStone(board, killerMove, defaultSettings)

      assert(result.isDefined, "The move should be valid because it captures the opponent")
      
      val (newBoard, capturedCount) = result.get
      assert(capturedCount == 2, s"Should capture 2 White stones, captured: $capturedCount")
      assert(newBoard.contains(killerMove), "The killer stone should remain on the board")
      assert(!newBoard.contains(S(0, 1, White)), "White stone at (0,1) should be gone")
      assert(!newBoard.contains(S(1, 0, White)), "White stone at (1,0) should be gone")

    /**
   * Tests the "Ko" rule.
   * Verifies that a player cannot make a move that repeats the board position from the previous turn.
   */
    test("The Ko Rule : placing where a stone got immediately captured should be forbidden"):
      val u1 = "Viktor Kuncak"
      val u2 = "Parallelism enjoyer"
      val st =sm.init(List(u1,u2))
      var state = transition( st, u1, Event.FormComplete(0, 6.5, GameSettings(5,5,Normal,0.5), Black))
      

      val moves = Seq(
        (u1, S(0,1,Black)), (u2, S(3,1,White)),
        (u1, S(1,0,Black)), (u2, S(2,0,White)),
        (u1, S(1,2,Black)), (u2, S(2,2,White)),
        (u1, S(2,1,Black))
      )
      
      for (u, m) <- moves do state = transition(state, u, Event.Playing(PlayStone(m)))
      
      val koCapture = S(1,1,White)
      state = transition(state, u2, Event.Playing(PlayStone(koCapture)))

      sm.transition(state)(u1, Event.Playing(PlayStone(S(2,1,Black)))) match
      case Success(actions) =>
        val alert = actions.collectFirst { case Action.Alert(msg) => msg }
        assert(alert.isDefined, s"Expected Alert containing \"Ko\", but got no Alert.")
        assert(alert.get.contains("Ko"), s"Expected Alert containing \"Ko\", got '${alert.get}'")
      case Failure(_) => fail("Transition failed unexpectedly")

    /**
   * Tests simple territory scoring.
   * Empty intersections surrounded by one color count as territory points for that color.
   */
    test("GoRules: Scoring in simple case"):
      val settings = GameSettings(3,3,Normal,0.0)
      val board = Seq(S(1,0,Black), S(0,1,Black), S(1,1,Black), S(2,1, White))
      val p1 = Player("Stephen Curry Prime", 0, Black)
      val p2 = Player("Lebron James on his 40's", 0, White)
      val scores = GoRules.calculatePoints(board, settings, (p1, p2))
      val blackScore = scores(Black)
      val whiteScore = scores(White)
      assert(whiteScore == 0.0, s"White should have 0 points (no territory), got $whiteScore")
      assert(blackScore == 1.0, s"Black should have 1 point (territory at 0,0), got $blackScore")

    /**
   * Tests a more complex 9x9 game scoring scenario.
   * Includes territory, captured stones, and Komi (compensation points for White).
   */
    test("GoRules: 9x9 Go game score testing"):
      val blackWall   = (0 to 8).map(y => S(2, y, Black))
      val blackExtras = Seq(S(1, 4, Black), S(1, 5, Black), S(4, 2, Black), S(4, 6, Black))


      val whiteWall   = (0 to 8).map(y => S(6, y, White)) 
      val whiteExtras = Seq(S(7, 0, White), S(7, 1, White), S(7, 8, White), S(4, 4, White))

      val board = blackWall ++ blackExtras ++ whiteWall ++ whiteExtras


      val scores = GoRules.calculatePoints(board, defaultSettings, (player1, player2))
      // Black: 16 (Territory) + 21 (Captures) = 37
      val expectedBlack = 16.0 + 21
      
      // White: 15 (Territory) + 10 (Captures) + 6.5 (Komi) = 31.5
      val expectedWhite = 15.0 + 10.0 + 6.5
      println(scores)
      assert(scores(Black) == expectedBlack, "Black score mismatch")
      assert(scores(White) == expectedWhite, "White score mismatch")


    /**
   * Tests the basic State Machine flow for turn-taking.
   * Verifies that after Black plays, the turn switches to White, and boards are updated.
   */
    test("StateMachine: Basic Turn Taking"):
      val u1 = "Michael Jackson"
      val u2 = "Shakespear"
      var state = sm.init(Seq(u1,u2))
      state = sm.transition(state)(u1, FormComplete(0, 6.5, defaultSettings, Black))
        .get.head.asInstanceOf[Action.Render[State]].st
      
      val (p1, p2) = state.players.get
    
      val move1 = PlayStone(S(2,2,Black))
      val res1 = sm.transition(state)(u1, Event.Playing(move1))
      state = res1.get.head.asInstanceOf[Action.Render[State]].st
      
     
      assert(state.board.contains(S(2,2,Black)))
  
      state.phase match
        case GamePhase.Playing(_, _, turn) => assert(turn == White, "Turn should swap to White")
        case _ => fail("Wrong phase")

      val move2 = PlayStone(S(3,3,White))
      val res2 = sm.transition(state)(u2, Event.Playing(move2))
      state = res2.get.head.asInstanceOf[Action.Render[State]].st
      assert(state.board.contains(S(3,3,White)))
    
    /**
   * Tests State Machine validation logic for illegal moves.
   * 1. Attempting to play out of turn.
   * 2. Attempting to place a stone on top of an existing stone.
   */
    test("StateMachine: Rule Enforcement (Wrong Turn, Occupied)"):
      val u1 = "Clément Pit-Claudel"
      val u2 = "Martin Odersky"
      var state = sm.init(Seq(u1, u2))
      state = sm.transition(state)(u1, FormComplete(0, 6.5, defaultSettings, Black))
        .get.head.asInstanceOf[Action.Render[State]].st
        
      // 1. White tries to play on Black's turn
      val resInv = sm.transition(state)(u2, Event.Playing(PlayStone(S(0,0,White))))
      val notYourTurn =resInv.get.head
      notYourTurn match
        case Action.Alert(msg) => assert(msg.contains("It's not your turn"))
        case _ => fail("Expected an alert, got another state")
    
      
      // 2. Black plays
      state = sm.transition(state)(u1, Event.Playing(PlayStone(S(0,0,Black))))
        .get.head.asInstanceOf[Action.Render[State]].st
        
      // 3. White tries to play on top of Black
      val resOcc = sm.transition(state)(u2, Event.Playing(PlayStone(S(0,0,White))))
      val alreadyPlace = resOcc.get.head
      alreadyPlace match
        case Action.Alert(msg) => assert(msg.contains("already a stone"))
        case _ => fail("Expected an alert, got another state")

    /**
   * Tests input validation during Game Creation.
   * Checks that invalid settings (non-integer Komi when it shouldn't be, negative dimensions, etc.) trigger Alerts.
   */
    test("Setup: Validations on Game Creation"):
      val u1 = "Guillaume Tell"
      val u2 =  "Henri Dunant"
      val clients = List(u1,u2)
      val init = sm.init(clients)
      
      val evtIntKomi = Event.FormComplete(0, 7.0, GameSettings(9, 9, Normal, 7.0), Black)
      expectAlert(sm.transition(init)(u1, evtIntKomi), "Komi must not be a integer")

      val evtBadDim = Event.FormComplete(0, 6.5, GameSettings(-5, 9, Normal, 6.5), Black)
      expectAlert(sm.transition(init)(u1, evtBadDim), "Board dimensions must be positive")

      val evtBadPen = Event.FormComplete(-1, 6.5, GameSettings(9, 9, Normal, 6.5), Black)
      expectAlert(sm.transition(init)(u1, evtBadPen), "Penalty cannot be negative")

      val evtValid = Event.FormComplete(0, 6.5, GameSettings(9, 9, Normal, 6.5), Black)
      val res = sm.transition(init)(u1, evtValid)
      assert(res.isSuccess)
      val st = nextState(res)
      assert(st.phase.isInstanceOf[GamePhase.Playing])
      assert(st.board.isEmpty)

    /**
   * Tests that placing a stone outside the board boundaries triggers an Alert.
   */
    test("Out of bound stone should trigger an Alert"):
      val u1 = "A Random Player, Maybe Roger Federer"
      val u2 = ""
      val init = sm.init(List(u1,u2))
      val event = Event.FormComplete(0, 6.5, GameSettings(9, 9, Normal, 6.5), Black)
      val res = sm.transition(init)(u1, event)
      val st = res.get.head.asInstanceOf[Action.Render[State]].st  
      val outOfBounds = PlayStone(Stone(Coordinates(99, 99), Black))
      expectAlert(sm.transition(st)(u1, Event.Playing(outOfBounds)), "out of bounds")

    /**
   * Tests the full phase transition flow:
   * Playing -> Double Pass (Game End trigger) -> Marking Phase (Select Dead Stones) -> Both Agree -> Endgame (Scoring).
   */
    test("Transitions: Play -> Double Pass -> Marking -> Agree -> End"):
      val u1 = "Tobey Maguire"
      val u2 = "SpiderMan"
      var state = transition(sm.init(List(u1,u2)), u1, Event.FormComplete(0, 0.5, GameSettings(9,9,Normal,0.5), Black))
      
      state = transition(state, u1, Event.Playing(PlayStone(S(0,0,Black))))
      state = transition(state, u2, Event.Playing(PlayStone(S(8,8,White))))
      

      state = transition(state, u1, Event.Playing(Pass))
      assert(state.phase.isInstanceOf[GamePhase.Playing]) 
      state = transition(state, u2, Event.Playing(Pass))
      assert(state.phase.isInstanceOf[GamePhase.ChoosingAliveOrDead], "Should be in Marking phase")
      

      state = transition(state, u1, Event.markingAliveOrDead(MarkingMove.markStone(S(0,0,Black))))
      state.phase match
        case GamePhase.ChoosingAliveOrDead(_, dead, _, _) => assert(dead.flatten.contains(S(0,0,Black)))
        case _ => fail("Wrong phase")


      state = transition(state, u1, Event.markingAliveOrDead(MarkingMove.Agree))
      state.phase match
        case GamePhase.ChoosingAliveOrDead(_, _, agreeing, _) => assert(agreeing.contains(u1))
        case _ => fail("Wrong phase")

      state = transition(state, u2, Event.markingAliveOrDead(MarkingMove.Agree))
      assert(state.phase.isInstanceOf[GamePhase.Endgame], "Should be in Endgame")
      

      state.phase match
        case GamePhase.Endgame(winner, _) => assert(winner == White)
        case _ => fail("Endgame incorrect")

    /**
   * Tests the disagreement logic in the Marking phase.
   * If players disagree on which stones are dead, they return to the Playing phase to resolve the dispute.
   */
    test("Transitions: Marking -> Disagree -> Resume Playing"):
      val u1 = "Ada Lovelace"
      val u2 = "Alan Turing"
      var state = transition(sm.init(List(u1,u2)), u1, Event.FormComplete(0, 0.5, GameSettings(9,9,Normal,0.5), Black))
      state = transition(state, u1, Event.Playing(Pass))
      state = transition(state, u2, Event.Playing(Pass))
      
      assert(state.phase.isInstanceOf[GamePhase.ChoosingAliveOrDead])
      
      state = transition(state, u1, Event.markingAliveOrDead(MarkingMove.Disagree))

      assert(state.phase.isInstanceOf[GamePhase.Playing])
      state.phase match
        case GamePhase.Playing(_, _, turn) => assert(turn == Black, "Turn should revert to state before marking")
        case _ => fail("Not a Playing Phase")

    /**
   * Tests the Play Again functionality.
   * Verifies that after a game ends (e.g., via Resign), a player can trigger a reset to the setup phase.
   */
    test("Endgame: Play Again"):
      val u1 = "Steve Jobs"
      val u2 = "Tim Cook"
      var state = transition(sm.init(List(u1,u2)), u1, Event.FormComplete(0, 0.5, GameSettings(9,9,Normal,0.5), Black))

      state = transition(state, u1, Event.Playing(Resign))
      assert(state.phase.isInstanceOf[GamePhase.Endgame])
      

      state = transition(state, u1, Event.playAgain)
      assert(state.phase == GamePhase.BeforeGameForm)
      assert(state.board.isEmpty)

    /**
   * Tests the Fog of War mechanic.
   * Verifies that players can only see their own stones and stones adjacent to them.
   * Hidden stones should not appear in the View sent to the player.
   */
    test("Fog Of War Logic"):
      val u1 = "Napoléon Bonaparte"
      val u2 = "Sun Tzu"
      var state = transition(sm.init(List(u1,u2)), u1, Event.FormComplete(0, 0.5, GameSettings(9,9,FogOfWar,0.5), Black))
      

      val stoneB = S(0,0,Black)
      val stoneW = S(8,8,White)
      state = state.copy(board = Seq(stoneB, stoneW))
      
      val viewU1 = sm.project(state)(u1)
      viewU1 match
        case View.Playing(pv) =>
          assert(pv.stones.contains(stoneB), "Black should see their own stone")
          assert(!pv.stones.contains(stoneW), "Black should NOT see White stone far away in Fog")
          assert(pv.hiddenTerritory.isDefined, "Hidden territory should be calculated")
        case _ => fail("Wrong View")

      val viewU2 = sm.project(state)(u2)
      viewU2 match
        case View.Playing(pv) =>
          assert(pv.stones.contains(stoneW), "White should see their own stone")
          assert(!pv.stones.contains(stoneB), "White should NOT see Black stone far away")
        case _ => fail("Wrong View")

    /**
   * Tests that the opponent's last move is masked as "NoMove" in Fog of War
   * if the move occurred in an area not visible to the current player.
   */
    test("Fog of War: Last Move Privacy"):
      val u1 = "Ninja"
      val u2 = "Samurai"

      var state = transition(sm.init(List(u1,u2)), u1, Event.FormComplete(0, 0.5, GameSettings(9,9,FogOfWar,0.5), Black))
      
 
      state = transition(state, u1, Event.Playing(PlayStone(S(0,0,Black))))
      
    
      val viewForP2 = sm.project(state)(u2)
      
      viewForP2 match
        case View.Playing(pv) =>
          assert(pv.lastPlayedMove == Move.NoMove, 
            s"Opponent move in fog should be masked as NoMove, but was ${pv.lastPlayedMove}")
          assert(!pv.stones.contains(S(0,0,Black)), "Stone itself should not be in the list")
        case _ => fail("Wrong view type")
    
    /**
   * Tests the stone marking toggle logic.
   * Verifies that clicking a stone in the marking phase adds it to the "dead" list,
   * and clicking it again removes it (toggles status).
   */
    test("Marking Phase: Toggle Logic"):
      val u1 = "Marker"
      val u2 = "Checker"
  
      var state = transition(sm.init(List(u1,u2)), u1, Event.FormComplete(0, 0.5, GameSettings(9,9,Normal,0.5), Black))
      

      state = state.copy(board = Seq(S(0,0,Black))) 
      
      state = transition(state, u1, Event.Playing(Pass))
      state = transition(state, u2, Event.Playing(Pass))
      
      state = transition(state, u1, Event.markingAliveOrDead(MarkingMove.markStone(S(0,0,Black))))
      
      state.phase match 
        case GamePhase.ChoosingAliveOrDead(_, dead, _, _) => 
           assert(dead.flatten.contains(S(0,0,Black)), "Stone should be in dead list")
        case _ => fail("Wrong phase")

      state = state.copy(phase = state.phase match {
        case p: GamePhase.ChoosingAliveOrDead => 
             p.copy(moveAvailable = java.time.LocalDateTime.now().minusSeconds(1))
        case other => other
      })

      state = transition(state, u1, Event.markingAliveOrDead(MarkingMove.markStone(S(0,0,Black))))
      
      state.phase match 
        case GamePhase.ChoosingAliveOrDead(_, dead, _, _) => 
           assert(!dead.flatten.contains(S(0,0,Black)), "Stone should be removed from dead list (toggled)")
        case _ => fail("Wrong phase")