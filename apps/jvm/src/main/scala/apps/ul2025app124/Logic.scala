package apps.ul2025app124


import cs214.webapp.*
import ujson.Value
import scala.util.Try
import scala.caps.use
import cs214.webapp.Action

import scala.util.Random

/**
 * Object containing the pure functional game rules for Go.
 * This includes logic for capturing stones, checking liberties, scoring, and board setup.
 */
object GoRules:
  /**
   * Finds the connected chain of stones of the same color starting from a specific stone.
   *
   * @param stoneMarked The starting stone.
   * @param board The current state of the board.
   * @return A set of stones belonging to the same chain.
   */
  def getChainFromStone(stoneMarked: Stone, board: BoardState): Set[Stone] = 
    {val stoneAtCoord = board.iterator.map(s => s.coordinates -> s).toMap
    stoneAtCoord.get(stoneMarked.coordinates) match
      case None => Set.empty
      case Some(start) =>
        val owner = start.owner
        def bfs(frontier: List[Stone], seen: Set[Coordinates], acc: Set[Stone]): Set[Stone] =
          frontier match
            case Nil => acc
            case current :: rest =>
              if seen.contains(current.coordinates) then
                bfs(rest, seen, acc)
              else
                val c = current.coordinates
                val neighborsCoords = List(
                  Coordinates(c.x + 1, c.y),
                  Coordinates(c.x - 1, c.y),
                  Coordinates(c.x, c.y + 1),
                  Coordinates(c.x, c.y - 1)
                )
                val sameColorNeighbors = neighborsCoords.flatMap(stoneAtCoord.get).filter(_.owner == owner)
                bfs(sameColorNeighbors ::: rest, seen + c, acc + current)
                
        bfs(List(start), Set.empty, Set.empty)}.ensuring(_.forall(board.contains))


  /**
   * Removes dead stone chains from the board and counts them as captures.
   *
   * @param board The current board state.
   * @param deadCurrents A sequence of sets of stones marked as dead.
   * @return A tuple containing the new board state and a map of captured stones per player color.
   */
  def removeDeadCurrents(
      board: BoardState,
      deadCurrents: Seq[Set[Stone]]
  ): (BoardState, Map[PlayerColor, Int]) = {
    require(deadCurrents.flatten.toSet.subsetOf(board.toSet))
    val deadStones = deadCurrents.flatten

    (board.filterNot(stone => deadStones.contains(stone)), deadStones.groupBy(_.owner).view.mapValues(_.size).toMap)}.ensuring{case (newBoard, _)
    => !newBoard.exists(deadCurrents.flatten.toSet.contains)}

  /**
   * Attempts to play a stone on the board.
   * Handles capture of opponent stones and checks for suicide and Ko rules (partially).
   * Note: Full Ko rule check requires history comparison, which is done in the Logic class. IsDead check is performed here.
   *
   * @param board The current board state.
   * @param stone The stone to be played.
   * @param settings The game settings.
   * @return Some((newBoard, capturedCount)) if the move is valid, None otherwise (e.g., suicide).
   */
  def playStone(
      board: BoardState,
      stone: Stone,
      settings: GameSettings
  ): Option[(BoardState, Int)] = 
    val newBoard = board :+ stone

    def loop(remaining: Set[Stone], acc: Seq[Set[Stone]]): Seq[Set[Stone]] =
      if remaining.isEmpty then acc
      else
        val seed = remaining.head
        val chain = getChainFromStone(seed, newBoard)
        loop(remaining -- chain, acc :+ chain)

    val chains = loop(newBoard.toSet, Seq.empty)
    
    val opponentDeadChains = chains.filter(c => c.nonEmpty && c.head.owner != stone.owner && isDead(c, newBoard, settings))
    val opponentDeadStones = opponentDeadChains.flatten.toSet
    val boardAfterOpponentCapture = newBoard.filterNot(opponentDeadStones.contains)

    val selfChain = getChainFromStone(stone, boardAfterOpponentCapture)
    val selfDead = isDead(selfChain, boardAfterOpponentCapture, settings)
    if selfDead then None
    else Some(boardAfterOpponentCapture, opponentDeadStones.size)
    
  /**
   * Checks if a chain of stones is dead (has no liberties).
   *
   * @param chain The chain of stones to check.
   * @param board The current board state.
   * @param settings The game settings (for board boundaries).
   * @return true if the chain has no liberties, false otherwise.
   */
  def isDead(chain: Set[Stone], board: BoardState, settings: GameSettings): Boolean =
    {require(chain.subsetOf(board.toSet))
    val occupied = board.map(_.coordinates).toSet

    def neighbors(c: Coordinates): List[Coordinates] =
      List(
          Coordinates(c.x + 1, c.y),
          Coordinates(c.x - 1, c.y),
          Coordinates(c.x, c.y + 1),
          Coordinates(c.x, c.y - 1)
        ).filter(n => n.x >= 0 && n.x < settings.width && n.y >= 0 && n.y < settings.height)

    val isAlive = chain.exists { s =>
          neighbors(s.coordinates).exists(n => !occupied.contains(n))
        }
    !isAlive}

  /**
   * Calculates the territory score for each player using flood filling.
   * Assumes dead stones have already been removed.
   *
   * @param board The final board state.
   * @param settings The game settings.
   * @param players The players with their current captured stone counts.
   * @return A map of total score (captured + territory + komi) for each player color.
   */
  def calculatePoints(
      board: BoardState,
      settings: GameSettings,
      players: (Player, Player)
  ): Map[PlayerColor, Double] =
    val occupied = board.map(s => s.coordinates -> s.owner).toMap

    def neighbors(c: Coordinates): List[Coordinates] =
      List(
        Coordinates(c.x + 1, c.y),
        Coordinates(c.x - 1, c.y),
        Coordinates(c.x, c.y + 1),
        Coordinates(c.x, c.y - 1)
      ).filter(n => n.x >= 0 && n.x < settings.width && n.y >= 0 && n.y < settings.height)

    def floodRegion(start: Coordinates, seen: Set[Coordinates]): (Set[Coordinates], Set[PlayerColor]) =

      def loop(queue: List[Coordinates], visited: Set[Coordinates], borders: Set[PlayerColor]): (Set[Coordinates], Set[PlayerColor]) =
        queue match
          case Nil => (visited, borders)
          case coord :: rest =>
            if visited.contains(coord) then loop(rest, visited, borders)
            else
              val (nextQueue, newBorders) = neighbors(coord).foldLeft((rest, borders)) { case ((q, b), n) =>
                occupied.get(n) match
                  case Some(color) => (q, b + color)
                  case None => if visited.contains(n) || q.contains(n) then (q, b) else (n :: q, b)
              }
              loop(nextQueue, visited + coord, newBorders)
      loop(List(start), seen, Set.empty)

    def scan(remaining: Set[Coordinates], acc: Map[PlayerColor, Int]): Map[PlayerColor, Int] =
      if remaining.isEmpty then acc
      else
        val seed = remaining.head
        val (region, borders) = floodRegion(seed, Set.empty)
        val updatedAcc =
          if borders.size == 1 then
            val ownerOfRegion = borders.head
            acc.updated(ownerOfRegion, acc.getOrElse(ownerOfRegion, 0) + region.size)
          else acc
        scan(remaining -- region, updatedAcc)

    val emptyCoords =
      (for
        x <- 0 until settings.width
        y <- 0 until settings.height
        c = Coordinates(x, y)
        if !occupied.contains(c)
      yield c).toSet

    val territory = scan(emptyCoords, Map.empty).view.mapValues(_.toDouble).toMap
    val pointsWithKomi = territory.updated(PlayerColor.White, territory.getOrElse(PlayerColor.White, 0.0) + settings.komi)
    .updated(PlayerColor.Black, territory.getOrElse(PlayerColor.Black, 0.0))
    List(players._1, players._2).map(p => p.color match
      case PlayerColor.Black => PlayerColor.Black -> (p.capturedStones + pointsWithKomi.getOrElse(PlayerColor.Black, 0.0))
      case PlayerColor.White => PlayerColor.White -> (p.capturedStones + pointsWithKomi.getOrElse(PlayerColor.White, 0.0))
    ).toMap


  /**
   * Generates a board with random penalty stones placed.
   * Note : to fairly select positions at random, the algorithm used is a Knuth's Algorithm S
   * 
   *
   * @param width Board width.
   * @param height Board height.
   * @param penalty Number of penalty stones (black stones) to place.
   * @return A list of stones representing the initial board state.
   */
  def boardWithRandomPenaltyStones(
      width: Int,
      height: Int,
      penalty: Int
  ): BoardState ={
    require(penalty <= width * height, "Penalty stones exceed board capacity")
    require(penalty >= 0, "Penalty stones cannot be negative")
    require(width > 0 && height > 0, "Board dimensions must be positive")
    val rand = new Random()
    
    val totalpositions = width * height
    var toPlace = penalty
    
    var stones : List[Stone] = List()

    var y = 0
    while y < height do
      var x = 0
      while x < width do
        val restPositions = totalpositions - (y * width + x)
        val prob = toPlace.toDouble / restPositions.toDouble
        if rand.nextDouble() < prob then
          stones = Stone(Coordinates(x, y), PlayerColor.Black ) :: stones
          toPlace -= 1
        x += 1
      y += 1
    
    stones
  }.ensuring(_.size == penalty)
  

/**
 * The main game logic state machine for the Go web application.
 * Manages game state transitions, player interactions, and view projections.
 */
class Logic extends server.StateMachine[Event, State, View]:

  val appInfo: AppInfo = AppInfo(
    id = "ul2025app124",
    name = "Go",
    description = "A simple Go webapp implementation supporting 2 players with basic rules. Has two modes: normal and fog of war. Using player decision for dead/alive marking.",
    year = 2025
  )

  override val wire = apps.ul2025app124.Wire
  

  /**
   * Initializes the game state.
   * @param clients The sequence of user IDs connecting to the game.
   * @return The initial state.
   * @throws Exception if player count is not exactly 2.
   */
  override def init(clients: Seq[UserId]): State = 
    if clients.length != 2 then
      throw new Exception("This game requires exactly 2 players to start.")
    State(
      clients,
      None,
      None,
      GamePhase.BeforeGameForm,
      Nil
    )

  /**
   * Projects the game state to a view for a specific user.
   * @param state The current game state.
   * @param userId The ID of the user requesting the view.
   * @return The view state for the user.
   */
  override def project(state: State)(userId: UserId): View = 
    state.phase match
      case GamePhase.BeforeGameForm => 
        projectBeforeGameForm(state, userId)
      case GamePhase.Playing(lastMove, lastState, turn) =>
        projectPlaying(state, userId, lastMove, turn)
      case GamePhase.ChoosingAliveOrDead(coolDown, deadChains, agreeing, turnBeforeMarking) =>
        projectChoosingAliveOrDead(state, userId, deadChains)
      case GamePhase.Endgame(winner, points) =>
        projectEndgame(state, userId, winner, points)

  private def projectBeforeGameForm(state: State, userId: UserId): View =
    val tosend = View.CreatingGame(userId == state.users.head)
    println(s"Projecting BeforeGameForm view to user $userId: $tosend")
    tosend

  private def projectPlaying(state: State, userId: UserId, lastMove: Move, turn: PlayerColor): View =
    val (viewingPlayer, otherPlayer) = getPlayers(state, userId)
    
    def isVisible(x:Int, y:Int):Boolean = state.settings.get.gameMode match
      case GameMode.FogOfWar => 
        state.board.exists(stone => math.abs(stone.coordinates.x - x) <= 1 && math.abs(stone.coordinates.y - y) <= 1 && stone.owner == viewingPlayer.color )
      case GameMode.Normal => 
        true

    val hiddenTerritory = 
      if state.settings.get.gameMode == GameMode.Normal then None
      else 
        Some(
          for
            x <- 0 until state.settings.get.width
            y <- 0 until state.settings.get.height
            if !isVisible(x, y)
          yield Coordinates(x, y) 
        )
        
    val lastMoveToShow = lastMove match
      case Move.NoMove => Move.NoMove
      case Move.Pass => Move.Pass
      case Move.Resign => Move.Resign
      case Move.PlayStone(stone) =>
        if isVisible(stone.coordinates.x, stone.coordinates.y) then
          Move.PlayStone(stone)
        else
          Move.NoMove // Hide
    
    View.Playing(PlayingView(
      settings = state.settings.get,
      viewingPlayer = viewingPlayer,
      otherPlayer = otherPlayer,
      playerThatMustPlay = turn,
      stones = state.board.filter(stone => isVisible(stone.coordinates.x, stone.coordinates.y)),
      lastPlayedMove = lastMoveToShow,
      hiddenTerritory = hiddenTerritory
    ))

  private def projectChoosingAliveOrDead(state: State, userId: UserId, deadChains: Seq[Set[Stone]]): View =
     val selectingPlayers = state.players match
          case Some(p1,p2) =>
            List(
                PlayerSelecting(
                p1.userId,
                p1.capturedStones,
                p1.color,
                state.phase match { case GamePhase.ChoosingAliveOrDead(_, _, agreeing, _) => agreeing.contains(p1.userId); case _ => false }
              ),
              PlayerSelecting(
                p2.userId,
                p2.capturedStones,
                p2.color,
                state.phase match { case GamePhase.ChoosingAliveOrDead(_, _, agreeing, _) => agreeing.contains(p2.userId); case _ => false }
              )
            )
          case _ => throw new Exception("Both players must be present in ChoosingAliveOrDead phase")

     View.SelectingDeadStones(
      SelectingStonesView(
        settings = state.settings.get,
        viewingPlayer = selectingPlayers.filter(p=>p.userId == userId).head,
        otherPlayer = selectingPlayers.filter(p=>p.userId != userId).head,
        aliveStone = state.board.filter(stone => !deadChains.flatten.contains(stone)),
        deadStones = deadChains.flatten
      )
    )

  private def projectEndgame(state: State, userId: UserId, winner: PlayerColor, points: Double): View =
    val pointsMap = GoRules.calculatePoints(state.board, state.settings.get, state.players.get)
    val scorePlayers = state.players match
      case Some(p1,p2) =>
        List(
            PlayerScore(
            p1.userId,
            p1.capturedStones,
            (pointsMap.getOrElse(p1.color, 0.0) - p1.capturedStones - (if p1.color == PlayerColor.White then state.settings.get.komi else 0)).toInt,
            pointsMap.getOrElse(p1.color,0.0),
            p1.color
          ),
          PlayerScore(
            p2.userId,
            p2.capturedStones,
            (pointsMap.getOrElse(p2.color,0.0) - p2.capturedStones - (if p2.color == PlayerColor.White then state.settings.get.komi else 0)).toInt,
            pointsMap.getOrElse(p2.color, 0.0),
            p2.color
          )
        )
      case _ => throw new Exception("Both players must be present in Endgame phase")
    
    // Handle endgame view
    View.GameFinished(
      finishedGameView(
        settings = state.settings.get,
        viewingPlayer = scorePlayers.filter(p=>p.userId == userId).head,
        otherPlayer = scorePlayers.filter(p=>p.userId != userId).head,
        stones = state.board,
        winner = winner
      )
    )
    

  private def getPlayers(state: State, userId: UserId): (Player, Player) =
    state.players match
      case Some(p1,p2) =>
        if p1.userId == userId then (p1, p2)
        else (p2, p1)
      case _ => throw new Exception("Both players must be present")

  /**
   * Handles state transitions based on incoming events from users.
   * @param state The current game state.
   * @param userId The ID of the user triggering the event.
   * @param event The event being triggered.
   * @return A Try containing a sequence of Actions (State updates or Alerts) or a failure.
   */
  override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] =
    Try:
      event match
        case Event.FormComplete(penalty, komi, gameSettings, player1Color) =>
          handleFormComplete(state, userId, penalty, komi, gameSettings, player1Color)

        case Event.Playing(move) => 
          handlePlaying(state, userId, move)

        case Event.markingAliveOrDead(markingMove) =>
          handleMarkingAliveOrDead(state, userId, markingMove)

        case Event.playAgain =>
          handlePlayAgain(state)

  private def handleFormComplete(state: State, userId: UserId, penalty: Int, komi: Double, gameSettings: GameSettings, player1Color: PlayerColor): Seq[Action[State]] =
    if(state.phase != GamePhase.BeforeGameForm) then
      List(Action.Alert("Game has already started!"))
    else if(penalty <0) then
      List(Action.Alert("Penalty cannot be negative!"))
    else if gameSettings.width <=0 || gameSettings.height <=0 then
      List(Action.Alert("Board dimensions must be positive!"))
    else if komi == komi.toInt then
      List(Action.Alert("Komi must not be a integer (e.g., 6.5, 7.5)!"))
    else
      val settings = GameSettings(
        width = gameSettings.width,
        height = gameSettings.height,
        gameSettings.gameMode,
        komi
      )

      val board = 
        if penalty == 0 then Seq()
        else
          GoRules.boardWithRandomPenaltyStones(
            settings.width,
            settings.height,
            penalty
          )
      
      val player1 = Player(userId,0, player1Color)
      val player2Color = if player1Color == PlayerColor.Black then PlayerColor.White else PlayerColor.Black
      val player2 = Player(
        state.users.filter(_ != userId).head,
        0,
        player2Color
      )

      List(
        Action.Render[State](
          State(
            state.users,
            Some(player1, player2),
            Some(settings),
            phase = GamePhase.Playing(
              lastMove = Move.NoMove,
              lastState = None,
              turn = PlayerColor.Black
            ),
            board = board
          )
        )
      )

  private def handlePlaying(state: State, userId: UserId, move: Move): Seq[Action[State]] =
    state.phase match
      case GamePhase.Playing(lastMove, lastState, turn) =>
        println("Processing move in Playing phase")
        val players = List(state.players.get._1, state.players.get._2)
        
        if players.exists(p => p.userId == userId && p.color != turn)  then
          println(s"User $userId is making a move but its not its turn: $move")
          List(Action.Alert("It's not your turn!"))
        else
          move match
            case Move.PlayStone(stone) =>
              handlePlayStone(state, lastState, turn, players, move, stone)
            
            case Move.Pass =>
              handlePass(state, lastMove, turn)
            
            case Move.Resign =>
              handleResign(state, turn)
            
            case Move.NoMove =>
              List(Action.Alert("Invalid move: NoMove"))
      
      case _ =>
        List(Action.Alert("Game is not in playing phase!"))

  private def handlePlayStone(state: State, lastState: Option[BoardState], turn: PlayerColor, players: Seq[Player], move: Move, stone: Stone): Seq[Action[State]] =
    if stone.owner != turn then
      println(s"Stone color ${stone.owner} does not match turn color $turn")
      List(Action.Alert("It's not your turn! (stone color mismatch)"))
    else if stone.coordinates.x <0 || stone.coordinates.x >= state.settings.get.width ||
        stone.coordinates.y <0 || stone.coordinates.y >= state.settings.get.height then
      println(s"Stone coordinates (${stone.coordinates.x}, ${stone.coordinates.y}) out of bounds")
      List(Action.Alert("Stone coordinates out of bounds!"))
    else if state.board.exists(s => s.coordinates == stone.coordinates) then
      println(s"There is already a stone at position (${stone.coordinates.x}, ${stone.coordinates.y})")
      List(Action.Alert("There is already a stone at that position!"))
    else
      val afterMove = GoRules.playStone(state.board, stone, state.settings.get)
      if afterMove.isEmpty then
        println(s"Move at (${stone.coordinates.x}, ${stone.coordinates.y}) is invalid (suicide)")
        List(Action.Alert("Invalid move!"))
      else if !lastState.isEmpty && afterMove.get._1.toSet == lastState.get.toSet  then 
        List(Action.Alert("Invalid move : Ko!"))
      else
        val nextTurn = if turn == PlayerColor.Black then PlayerColor.White else PlayerColor.Black
        val nextPlayers = players.map(p => 
          if p.color == turn then {
            p.copy(capturedStones = p.capturedStones + afterMove.get._2)
          }
          else p
        )

        println("last state : " + lastState.toString())
        println("new State : " + afterMove.get._1.toString() )
        List(
          Action.Render[State](
            state.copy(
              phase = GamePhase.Playing(
                lastMove = move,
                lastState = Some(state.board),
                turn = nextTurn
              ),
              board = afterMove.get._1,
              players = Some(
                  nextPlayers(0),
                  nextPlayers(1)
            )
          )
          ))

  private def handlePass(state: State, lastMove: Move, turn: PlayerColor): Seq[Action[State]] =
    println("Processing Pass move")
    if lastMove == Move.Pass then
      val nextTurn = if turn == PlayerColor.Black then PlayerColor.White else PlayerColor.Black
      List(
        Action.Alert("Both players passed! Game over."),
        Action.Render[State](
          state.copy(
            phase = GamePhase.ChoosingAliveOrDead(
              moveAvailable = java.time.LocalDateTime.now(),
              deadCurrent = Nil,
              agreeingPlayers = Seq(),
              turnBeforeMarking = nextTurn
          )
        )
      ))
    else
      val nextTurn = if turn == PlayerColor.Black then PlayerColor.White else PlayerColor.Black
      List(
        Action.Render[State](
          state.copy(
            phase = GamePhase.Playing(
              lastMove = Move.Pass,
              lastState = None,
              turn = nextTurn
            )
          )
        )
      )

  private def handleResign(state: State, turn: PlayerColor): Seq[Action[State]] =
    println(s"Player $turn resigned")
    val winner = if turn == PlayerColor.Black then PlayerColor.White else PlayerColor.Black
    val points = GoRules.calculatePoints(state.board, state.settings.get, state.players.get)
    println(s"Points at resignation: $points")
    val newState = state.copy(
          phase = GamePhase.Endgame(
            winner = winner,
            points = points.getOrElse(winner, 0) 
          )
        )
    println(s"New state after resignation: $newState")
    List(
      Action.Alert(s"${turn.toString()} resigned! ${winner.toString()} wins!"),
      Action.Render[State](
        newState
      )
    )

  private def handleMarkingAliveOrDead(state: State, userId: UserId, markingMove: MarkingMove): Seq[Action[State]] =
    state.phase match
      case GamePhase.ChoosingAliveOrDead(moveAvailable, deadCurrent, agreeing, turnBeforeMarking) =>
        markingMove match
          case MarkingMove.Disagree =>
            List(
              Action.Alert(s"${userId} disagreed with the current marking. Resuming game from before marking."),
              Action.Render[State](
                state.copy(
                  phase = GamePhase.Playing(
                    lastMove = Move.NoMove,
                    lastState = None,
                    turn = turnBeforeMarking
                  ),
                  board = state.board
              )
            ))

          case MarkingMove.Agree =>
            if agreeing.contains(userId) then
              List(Action.Alert("You have already agreed to finish marking."))
            else if agreeing.isEmpty then
              List(
                Action.Render[State](
                  state.copy(
                    phase = GamePhase.ChoosingAliveOrDead(
                      moveAvailable = moveAvailable,
                      deadCurrent = deadCurrent,
                      agreeingPlayers = agreeing :+ userId,
                      turnBeforeMarking = turnBeforeMarking
                    )
                  )
                )
              )
            else
              // Second player agrees, finish marking
              val (newBoard, pointsMap) = GoRules.removeDeadCurrents(state.board, deadCurrent)
              val players = List(state.players.get._1, state.players.get._2).map(p => 
                p.color match
                  case PlayerColor.Black => p.copy(capturedStones = pointsMap.getOrElse(PlayerColor.White, 0) + p.capturedStones)
                  case PlayerColor.White => p.copy(capturedStones = pointsMap.getOrElse(PlayerColor.Black, 0) + p.capturedStones)
              )
              val points = GoRules.calculatePoints(newBoard, state.settings.get, (players.head, players.tail.head))
            
              val (winnerColor, winnerPoints) =
                if points.getOrElse(PlayerColor.Black, 0.0) > points.getOrElse(PlayerColor.White, 0.0) then
                  (PlayerColor.Black, points.getOrElse(PlayerColor.Black, 0.0))
                else
                  (PlayerColor.White, points.getOrElse(PlayerColor.White, 0.0))

              List(
                Action.Alert(s"Marking finished! ${winnerColor.toString()} wins with ${winnerPoints} points."),
                Action.Render[State](
                  state.copy(
                    phase = GamePhase.Endgame(
                      winner = winnerColor,
                      points = winnerPoints
                    ),
                    board = newBoard,
                    players = Some(
                      players(0),
                      players(1)
                  ))
                )
              )
            
          case MarkingMove.markStone(stoneMarked) =>
            if java.time.LocalDateTime.now().compareTo(moveAvailable) <= 0  then
              List()
            else
              val chainMarked = GoRules.getChainFromStone(stoneMarked, state.board)
              if chainMarked.isEmpty then
                List()
              else
                val newDeadChains = 
                  if deadCurrent.exists(chain => chain == chainMarked) then
                    deadCurrent.filterNot(chain => chain == chainMarked)
                  else
                    deadCurrent :+ chainMarked
                
                List(
                  Action.Render[State](
                    state.copy(
                      phase = GamePhase.ChoosingAliveOrDead(
                        moveAvailable = java.time.LocalDateTime.now().plusSeconds(2),
                        deadCurrent = newDeadChains,
                        agreeingPlayers = Seq(),
                        turnBeforeMarking = turnBeforeMarking
                      )
                    )
                  )
                )
      
      case _ =>
        List(Action.Alert("Game is not in alive/dead marking phase!"))

  private def handlePlayAgain(state: State): Seq[Action[State]] =
    state.phase match
      case GamePhase.Endgame(winner, points) =>
        List(
          Action.Render[State](
            State(
              state.users,
              None,
              settings = None,
              phase = GamePhase.BeforeGameForm,
              board = Nil
            )
          )
        )
      case _ =>
        List(Action.Alert("Game is not in endgame phase!"))
