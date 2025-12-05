package apps
package ul2025app124

import cs214.webapp.*
import ujson.Value
import scala.util.Try
import scala.caps.use
import cs214.webapp.Action

import scala.util.Random


def getChainFromStone(stoneMarked: Stone, board: BoardState): Set[Stone] = 
  val stoneAtCoord = board.iterator.map(s => s.coordinates -> s).toMap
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
              
      bfs(List(start), Set.empty, Set.empty)


def removeDeadCurrents(
    board: BoardState,
    deadCurrents: Seq[Set[Stone]]
): (BoardState, Map[PlayerColor, Int]) =
  val deadStones = deadCurrents.flatten

  (board.filterNot(stone => deadStones.contains(stone)), deadStones.groupBy(_.owner).view.mapValues(_.size).toMap)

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
  
def isDead(chain: Set[Stone], board: BoardState, settings: GameSettings): Boolean =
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
  !isAlive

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


def boardWithRandomPenaltyStones(
    width: Int,
    height: Int,
    penalty: Int
): BoardState =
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
  
  

class Logic extends server.StateMachine[Event, State, View]:

  val appInfo: AppInfo = AppInfo(
    id = "ul2025app124",
    name = "Go",
    description = "A simple Go webapp",
    year = 2025
  )

  override val wire = ul2025app124.Wire
  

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

  override def project(state: State)(userId: UserId): View = 
    
    state.phase match
      case GamePhase.BeforeGameForm => 
        val tosend = View.CreatingGame(userId == state.users.head)
        println(s"Projecting BeforeGameForm view to user $userId: $tosend")
        tosend
      
      case GamePhase.Playing(lastMove, lastState, turn) =>
        val (viewingPlayer, otherPlayer) = state.players match
          case Some(p1,p2) =>
            if p1.userId == userId then (p1, p2)
            else (p2, p1)
          case _ => throw new Exception("Both players must be present in Playing phase")
        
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
          lastPlayedMove = lastMoveToShow
            ,
          hiddenTerritory = hiddenTerritory
        ))
      
      case GamePhase.ChoosingAliveOrDead(coolDown, deadChains,agreeing,  turnBeforeMarking) =>
        val selectingPlayers = state.players match
          case Some(p1,p2) =>
            
            List(
                PlayerSelecting(
                p1.userId,
                p1.capturedStones,
                p1.color,
                agreeing.contains(p1.userId)
              ),
              PlayerSelecting(
                p2.userId,
                p2.capturedStones,
                p2.color,
                agreeing.contains(p2.userId)
              )
            )
            
          case _ => throw new Exception("Both players must be present in ChoosingAliveOrDead phase")
        
        // Handle the alive/dead marking phase
        View.SelectingDeadStones(
          SelectingStonesView(
            settings = state.settings.get,
            viewingPlayer = selectingPlayers.filter(p=>p.userId == userId).head,
            otherPlayer = selectingPlayers.filter(p=>p.userId != userId).head,
            aliveStone = state.board.filter(stone => !deadChains.flatten.contains(stone)),
            deadStones = deadChains.flatten
          )
        )
      
      case GamePhase.Endgame(winner, points) =>

        val points = calculatePoints(state.board, state.settings.get, state.players.get)
        val scorePlayers = state.players match
          case Some(p1,p2) =>
            
            List(
                PlayerScore(
                p1.userId,
                p1.capturedStones,
                (points.getOrElse(p1.color, 0.0) - p1.capturedStones - (if p1.color == PlayerColor.White then state.settings.get.komi else 0)).toInt,
                points.getOrElse(p1.color,0.0).toInt, // TODO !!!!!!! DOUBLUE DOUBLE DOUBLEUI
                p1.color
              ),
              PlayerScore(
                p2.userId,
                p2.capturedStones,
                (points.getOrElse(p2.color,0.0) - p2.capturedStones - (if p2.color == PlayerColor.White then state.settings.get.komi else 0)).toInt,
                points.getOrElse(p2.color, 0.0).toInt,// TODO !!!!!!! DOUBLUE DOUBLE DOUBLEUI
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

  override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] =
    Try:
      event match
        case Event.FormComplete(penalty, komi, gameSettings, player1Color) =>
          if(state.phase != GamePhase.BeforeGameForm) then
            List(Action.Alert("Game has already started!"))
          else
          if(penalty <0) then
            List(Action.Alert("Penalty cannot be negative!"))
          else
          if gameSettings.width <=0 || gameSettings.height <=0 then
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
                boardWithRandomPenaltyStones(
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

        case Event.Playing(move) => 
  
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
                    if stone.owner != turn then
                      println(s"Stone color ${stone.owner} does not match turn color $turn")
                      List(Action.Alert("It's not your turn! (stone color mismatch)"))
                    else
                    if stone.coordinates.x <0 || stone.coordinates.x >= state.settings.get.width ||
                        stone.coordinates.y <0 || stone.coordinates.y >= state.settings.get.height then
                      println(s"Stone coordinates (${stone.coordinates.x}, ${stone.coordinates.y}) out of bounds")
                      List(Action.Alert("Stone coordinates out of bounds!"))
                    else
                    if state.board.exists(s => s.coordinates == stone.coordinates) then
                      println(s"There is already a stone at position (${stone.coordinates.x}, ${stone.coordinates.y})")
                      List(Action.Alert("There is already a stone at that position!"))
                    else
                      val afterMove = playStone(state.board, stone, state.settings.get)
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
                  
                  case Move.Pass =>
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
                              lastMove = move,
                              lastState = None,
                              turn = nextTurn
                            )
                          )
                        )
                      )
                  
                  case Move.Resign =>
                    println(s"Player $turn resigned")
                    //equality TODO
                    val winner = if turn == PlayerColor.Black then PlayerColor.White else PlayerColor.Black
                    val points = calculatePoints(state.board, state.settings.get, state.players.get)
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
                  
                  case Move.NoMove =>
                    List(Action.Alert("Invalid move: NoMove"))
            
            case _ =>
              List(Action.Alert("Game is not in playing phase!"))
          

        case Event.markingAliveOrDead(markingMove) =>
          
          state.phase match
            case GamePhase.ChoosingAliveOrDead(moveAvailable, deadCurrent, agreeing, turnBeforeMarking) =>
              markingMove match
                case MarkingMove.Disagree =>
                  // A player disagrees with the current marking
                  List(
                    Action.Alert(s"${userId} disagreed with the current marking. Resuming game from before marking."),
                    Action.Render[State](
                      state.copy(
                        phase = GamePhase.Playing(
                          lastMove = Move.NoMove,
                          lastState = None,
                          turn = turnBeforeMarking // Or determine whose turn it was before marking
                        ),
                        board = state.board // Reset board to state before marking
                    )
                  ))

                case MarkingMove.Agree =>
                  if agreeing.contains(userId) then
                    List(
                      Action.Alert("You have already agreed to finish marking."),
                    )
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
                    val (newBoard, pointsMap) = removeDeadCurrents(state.board, deadCurrent)
                    val players = List(state.players.get._1, state.players.get._2).map(p => 
                      p.color match
                        case PlayerColor.Black => p.copy(capturedStones = pointsMap.getOrElse(PlayerColor.White, 0) + p.capturedStones)
                        case PlayerColor.White => p.copy(capturedStones = pointsMap.getOrElse(PlayerColor.Black, 0) + p.capturedStones)
                    )
                    val points = calculatePoints(newBoard, state.settings.get, (players.head, players.tail.head))
                  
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
                          board = newBoard
                        )
                      )
                    )
                  
                case MarkingMove.markStone(stoneMarked) =>
                  if java.time.LocalDateTime.now().compareTo(moveAvailable) <= 0  then
                    List(/*Action.Alert("You are in cooldown period, cannot mark stones now!")*/)
                  else
                    val chainMarked = getChainFromStone(stoneMarked, state.board)
                    if chainMarked.isEmpty then
                      List(/*Action.Alert("No stone found at the specified coordinates!")*/)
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

        case Event.playAgain =>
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
    
    
