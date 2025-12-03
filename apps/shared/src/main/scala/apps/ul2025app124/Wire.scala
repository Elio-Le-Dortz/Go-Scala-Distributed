package apps.ul2025app124

import cs214.webapp.AppWire
import cs214.webapp.*
import cs214.webapp.DecodingException
import scala.util.{Failure, Success, Try}
import scala.collection.mutable.ArrayBuffer
import ujson.Value
import ujson.{Obj, Arr, Str, Num}

object Wire extends AppWire[Event, View]:
  import Event.*
  import Move.*
  import View.*
  import PlayerColor.*
  import GameMode.*
  import MarkingMove.*

  // --- Encode helpers ----------------------------------------------------
  def encodeCoordinates(c: Coordinates): Value =
    Obj(("x", Num(c.x)), ("y", Num(c.y)))

  def encodeStone(stone: Stone): Value =
    Obj(("StoneX", Num(stone.coordinates.x)),
        ("StoneY", Num(stone.coordinates.y)),
        ("owner", Str(stone.owner.toString())))

  def encodeStones(stones: Seq[Stone]): Value =
    // as flat array [x,y,owner, x,y,owner, ...]
    Arr(ArrayBuffer.from(stones.flatMap(s => Seq(Num(s.coordinates.x), Num(s.coordinates.y), Str(s.owner.toString())))))

  def encodePlayer(p: Player): Value =
    Obj(("userId", Str(p.userId)), ("capturedStones", Num(p.capturedStones)), ("color", Str(p.color.toString())))

  def encodePlayerSelecting(p: PlayerSelecting): Value =
    Obj(("userId", Str(p.userId)), ("capturedStones", Num(p.capturedStones)), ("color", Str(p.color.toString())), ("hasValidated", ujson.Bool(p.hasValidated)))

  def encodePlayerScore(p: PlayerScore): Value =
    Obj(("userId", Str(p.userId)), ("capturedStones", Num(p.capturedStones)), ("territory", Num(p.territory)), ("totalScore", Num(p.totalScore)), ("color", Str(p.color.toString())))

  def encodeGameSettings(s: GameSettings): Value =
    Obj(("width", Num(s.width)), ("height", Num(s.height)), ("gameMode", Str(s.gameMode.toString())), ("komi", Num(s.komi)))

  def encodeMove(move: Move): Value =
    move match
      case PlayStone(stone) => Obj(("PlayStone", encodeStone(stone)))
      case Pass => Str("Pass")
      case Resign => Str("Resign")
      case NoMove => Str("NoMove")

  def encodeMarkingMove(mm: MarkingMove): Value =
    mm match
      case markStone(stone) => Obj(("markStone", encodeStone(stone)))
      case Agree => Str("Agree")
      case Disagree => Str("Disagree")

  def encodeTerritory(opt: Option[Seq[Coordinates]]): Value =
    opt match
      case None => Str("None")
      case Some(coords) => Arr(ArrayBuffer.from(coords.flatMap(c => Seq(Num(c.x), Num(c.y)))))

  // --- Decode helpers ----------------------------------------------------
  def decodeColor(s: String): PlayerColor =
    s match
      case "White" => White
      case "Black" => Black
      case _ => throw IllegalArgumentException(s"Not a correct color: $s")

  def decodeGameMode(s: String): GameMode =
    s match
      case "Normal" => Normal
      case "FogOfWar" => FogOfWar
      case _ => throw IllegalArgumentException(s"not a correct gameMode: $s")

  private def flatNumsToCoords(nums: Seq[Int]): Seq[Coordinates] =
    nums.toList match
      case a::b::rest => Coordinates(a,b) +: flatNumsToCoords(rest)
      case Nil => Nil
      case _ => throw IllegalArgumentException("Odd number of coordinate integers")

  def decodeStones(arr: ArrayBuffer[Value]): Seq[Stone] =
    // arr contains mixed Num and Str in the pattern x,y,owner,x,y,owner
    val nums = ArrayBuffer.empty[Int]
    val owners = ArrayBuffer.empty[String]
    arr.foreach {
      case v if v.numOpt.isDefined => nums += v.num.toInt
      case v if v.strOpt.isDefined => owners += v.str
      case other => throw IllegalArgumentException(s"Unexpected stone array entry: $other")
    }
    val coords = if nums.isEmpty then Seq.empty else flatNumsToCoords(nums.toSeq)
    if coords.size != owners.size then throw IllegalArgumentException("Mismatch coords and owners lengths")
    coords.zip(owners).map((c, o) => Stone(c, decodeColor(o)))

  def decodeMove(json: Value): Move =
    if json.strOpt.isDefined then
      json.str match
        case "Pass" => Pass
        case "Resign" => Resign
        case "NoMove" => NoMove
        case other => throw IllegalArgumentException(s"Not a correct move: $other")
    else
      val o = json.obj
      if o.contains("PlayStone") then
        val m = o("PlayStone").obj
        val x = m("StoneX").num.toInt
        val y = m("StoneY").num.toInt
        val owner = decodeColor(m("owner").str)
        PlayStone(Stone(Coordinates(x,y), owner))
      else throw IllegalArgumentException("Unknown move object")

  def decodeMarkingMove(json: Value): MarkingMove =
    if json.strOpt.isDefined then
      json.str match
        case "Agree" => Agree
        case "Disagree" => Disagree
        case other => throw IllegalArgumentException(s"Unknown marking move string: $other")
    else
      val o = json.obj
      if o.contains("markStone") then
        val s = o("markStone").obj
        val x = s("StoneX").num.toInt
        val y = s("StoneY").num.toInt
        val owner = decodeColor(s("owner").str)
        markStone(Stone(Coordinates(x,y), owner))
      else throw IllegalArgumentException("Unknown marking move object")

  def decodeTerritory(json: Value): Option[Seq[Coordinates]] =
    if json.strOpt.isDefined && json.str == "None" then None
    else
      // array of nums -> coords
      Some(flatNumsToCoords(json.arr.map(_.num.toInt).toSeq))

  def decodePlayer(obj: ujson.Obj): Player =
    Player(obj("userId").str, obj("capturedStones").num.toInt, decodeColor(obj("color").str))

  def decodePlayerSelecting(obj: ujson.Obj): PlayerSelecting =
    PlayerSelecting(obj("userId").str, obj("capturedStones").num.toInt, decodeColor(obj("color").str), obj("hasValidated").bool)

  def decodePlayerScore(obj: ujson.Obj): PlayerScore =
    PlayerScore(obj("userId").str, obj("capturedStones").num.toInt, obj("territory").num.toInt, obj("totalScore").num.toInt, decodeColor(obj("color").str))

  def decodeGameSettings(obj: ujson.Obj): GameSettings =
    GameSettings(obj("width").num.toInt, obj("height").num.toInt, decodeGameMode(obj("gameMode").str), obj("komi").num)

  // --- Events WireFormat -----------------------------------------------
  object eventsFormatting extends WireFormat[Event]:
    override def encode(event: Event): ujson.Value =
      event match
        case Event.Playing(move) => Obj(("Playing", encodeMove(move)))
        case FormComplete(penalty, komi, settings, wantsToBeColor) =>
          Obj(("FormComplete", Obj(
            ("penalty", Num(penalty)),
            ("komi", Num(komi)),
            ("gameSettings", encodeGameSettings(settings)),
            ("wantsToBeColor", Str(wantsToBeColor.toString()))
          )))
        case markingAliveOrDead(mark) => Obj(("markingAliveOrDead", encodeMarkingMove(mark)))
        case playAgain => Str("playAgain")

    override def decode(json: Value): Try[Event] =
      Try {
        // json may be an object with a single field or a string
        json.objOpt match
          case Some(map) =>
            if map.contains("Playing") then
              val mv = map("Playing")
              Event.Playing(decodeMove(mv))
            else if map.contains("FormComplete") then
              val inner = map("FormComplete").obj
              val penalty = inner("penalty").num.toInt
              val komi = inner("komi").num
              val settings = decodeGameSettings(inner("gameSettings").obj)
              val color = decodeColor(inner("wantsToBeColor").str)
              FormComplete(penalty, komi, settings, color)
            else if map.contains("markingAliveOrDead") then
              val mm = decodeMarkingMove(map("markingAliveOrDead"))
              markingAliveOrDead(mm)
            else throw IllegalArgumentException("Unknown event object")
          case None => // maybe a string event
            json.strOpt match
              case Some("playAgain") => playAgain
              case Some(other) => throw IllegalArgumentException(s"Unknown string event: $other")
              case None => throw IllegalArgumentException("Unable to decode event")
      }

  // --- Views WireFormat ------------------------------------------------
  object viewsFormatting extends WireFormat[View]:
    override def encode(v: View): Value =
      v match
        case View.Playing(state) => Obj(("PlayingView", encodePlayingView(state)))
        case CreatingGame(isCreator) => Obj(("CreatingGame", ujson.Bool(isCreator)))
        case SelectingDeadStones(state) => Obj(("SelectingDeadStonesView", encodeSelectingView(state)))
        case GameFinished(state) => Obj(("GameFinishedView", encodeFinishedView(state)))

    // encode PlayingView
    def encodePlayingView(state: PlayingView): Value =
      val s = state.settings
      Obj(
        ("Width", Num(s.width)),
        ("Height", Num(s.height)),
        ("GameMode", Str(s.gameMode.toString())),
        ("komi", Num(state.settings.komi)),
        ("Id1", Str(state.viewingPlayer.userId)),
        ("capturedStones1", Num(state.viewingPlayer.capturedStones)),
        ("Color1", Str(state.viewingPlayer.color.toString())),
        ("Id2", Str(state.otherPlayer.userId)),
        ("capturedStones2", Num(state.otherPlayer.capturedStones)),
        ("Color2", Str(state.otherPlayer.color.toString())),
        ("TurnTo", Str(state.playerThatMustPlay.toString())),
        ("Stones", encodeStones(state.stones)),
        ("Played", encodeMove(state.lastPlayedMove)),
        ("Hidden", encodeTerritory(state.hiddenTerritory))
      )

    // encode SelectingStonesView
    def encodeSelectingView(s: SelectingStonesView): Value =
      Obj(
        ("Width", Num(s.settings.width)),
        ("Height", Num(s.settings.height)),
        ("GameMode", Str(s.settings.gameMode.toString())),
        ("komi", Num(s.settings.komi)),
        ("Id1", Str(s.viewingPlayer.userId)),
        ("capturedStones1", Num(s.viewingPlayer.capturedStones)),
        ("Color1", Str(s.viewingPlayer.color.toString())),
        ("HasValidated1", ujson.Bool(s.viewingPlayer.hasValidated)),
        ("Id2", Str(s.otherPlayer.userId)),
        ("capturedStones2", Num(s.otherPlayer.capturedStones)),
        ("Color2", Str(s.otherPlayer.color.toString())),
        ("HasValidated2", ujson.Bool(s.otherPlayer.hasValidated)),
        ("AliveStones", encodeStones(s.aliveStone)),
        ("DeadStones", encodeStones(s.deadStones))
      )

    // encode finishedGameView
    def encodeFinishedView(f: finishedGameView): Value =
      Obj(
        ("Width", Num(f.settings.width)),
        ("Height", Num(f.settings.height)),
        ("GameMode", Str(f.settings.gameMode.toString())),
        ("komi", Num(f.settings.komi)),
        ("Id1", Str(f.viewingPlayer.userId)),
        ("capturedStones1", Num(f.viewingPlayer.capturedStones)),
        ("territory1", Num(f.viewingPlayer.territory)),
        ("totalScore1", Num(f.viewingPlayer.totalScore)),
        ("Color1", Str(f.viewingPlayer.color.toString())),
        ("Id2", Str(f.otherPlayer.userId)),
        ("capturedStones2", Num(f.otherPlayer.capturedStones)),
        ("territory2", Num(f.otherPlayer.territory)),
        ("totalScore2", Num(f.otherPlayer.totalScore)),
        ("Color2", Str(f.otherPlayer.color.toString())),
        ("Stones", encodeStones(f.stones)),
        ("Winner", Str(f.winner.toString()))
      )

    // decode
    override def decode(json: Value): Try[View] =
      Try {
        val objOpt = json.objOpt
        if objOpt.isEmpty then throw IllegalArgumentException("Not a view object")
        val obj = objOpt.get
        if obj.contains("PlayingView") then
          val state = obj("PlayingView").obj
          val width = state("Width").num.toInt
          val height = state("Height").num.toInt
          val komi = state("komi").num
          val gameMode = decodeGameMode(state("GameMode").str)
          val id1 = state("Id1").str
          val id2 = state("Id2").str
          val cap1 = state("capturedStones1").num.toInt
          val cap2 = state("capturedStones2").num.toInt
          val color1 = decodeColor(state("Color1").str)
          val color2 = decodeColor(state("Color2").str)
          val turn = decodeColor(state("TurnTo").str)
          val stones = decodeStones(state("Stones").arr)
          val lastMove = decodeMove(state("Played"))
          val hidden = decodeTerritory(state("Hidden"))
          View.Playing(PlayingView(GameSettings(width, height, gameMode, komi), Player(id1, cap1, color1), Player(id2, cap2, color2), turn, stones, lastMove, hidden))
        else if obj.contains("CreatingGame") then
          val isCreator = obj("CreatingGame").bool
          CreatingGame(isCreator)
        else if obj.contains("SelectingDeadStonesView") then
          val st = obj("SelectingDeadStonesView").obj
          val width = st("Width").num.toInt
          val height = st("Height").num.toInt
          val gameMode = decodeGameMode(st("GameMode").str)
          val komi = st("komi").num
          val settings = GameSettings(width, height, gameMode, komi)
          val vp = decodePlayerSelecting(st)
          val op = decodePlayerSelecting(st) // careful: both players are in same obj; but fields are named Id1/Id2 etc.
          // proper extraction:
          val viewing = PlayerSelecting(st("Id1").str, st("capturedStones1").num.toInt, decodeColor(st("Color1").str), st("HasValidated1").bool)
          val other = PlayerSelecting(st("Id2").str, st("capturedStones2").num.toInt, decodeColor(st("Color2").str), st("HasValidated2").bool)
          val alive = decodeStones(st("AliveStones").arr)
          val dead = decodeStones(st("DeadStones").arr)
          SelectingDeadStones(SelectingStonesView(settings, viewing, other, alive, dead))
        else if obj.contains("GameFinishedView") then
          val st = obj("GameFinishedView").obj
          val width = st("Width").num.toInt
          val height = st("Height").num.toInt
          val gameMode = decodeGameMode(st("GameMode").str)
          val komi = st("komi").num
          val settings = GameSettings(width, height, gameMode,komi)
          val viewing = PlayerScore(st("Id1").str, st("capturedStones1").num.toInt, st("territory1").num.toInt, st("totalScore1").num.toInt, decodeColor(st("Color1").str))
          val other = PlayerScore(st("Id2").str, st("capturedStones2").num.toInt, st("territory2").num.toInt, st("totalScore2").num.toInt, decodeColor(st("Color2").str))
          val stones = decodeStones(st("Stones").arr)
          val winner = decodeColor(st("Winner").str)
          GameFinished(finishedGameView(settings, viewing, other, stones, winner))
        else throw IllegalArgumentException("Unknown view variant")
      }

  // public vals required by AppWire
  val eventFormat: cs214.webapp.WireFormat[apps.ul2025app124.Event] = eventsFormatting
  val viewFormat: cs214.webapp.WireFormat[apps.ul2025app124.View] = viewsFormatting