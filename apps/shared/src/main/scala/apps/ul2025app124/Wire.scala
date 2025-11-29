package apps.ul2025app124

import cs214.webapp.AppWire
import cs214.webapp.*
import cs214.webapp.DecodingException
import scala.util.{Failure, Success, Try}
import scala.collection.mutable.ArrayBuffer

object Wire extends AppWire[Event, View]:
  import Event.*
  import Move.*
  import View.*
  import ujson.*
  import PlayerColor.*
  
  def encodeMove(move: Move): Value =
        move match
          case PlayStone(stone) => Obj(("PlayStone", encodeStone(stone)))
          case Pass => Str("Pass")
          case Resign => Str("Resign")
          case NoMove => Str("NoMove")

  def encodeStone(stone: Stone): Value =
        Obj(("StoneX", Num(stone.coordinates.x)),
        ("StoneY", Num(stone.coordinates.y)), 
        ("owner", Str(stone.owner.toString())))


  object eventsFormatting extends WireFormat[Event]:
      override def encode(event: Event): ujson.Value =
        event match
          case Event.Playing(move) => Obj(("Playing", encodeMove(move)))
        
    

      override def decode(json: Value): Try[Event] =
        Try {
          val play = json.objOpt
          if play.isDefined then
            play.get("Playing") match
              case value => 
                val move = value.objOpt
                if move.isDefined then
                  val stone = move.get("PlayStone").obj
                  val stoneX = stone("StoneX").num.toInt
                  val stoneY = stone("StoneY").num.toInt
                  val owner = stone("owner").str
                  owner match
                    case "Black" => Event.Playing(PlayStone(Stone(Coordinates(stoneX, stoneY), Black)))
                    case "White" => Event.Playing(PlayStone(Stone(Coordinates(stoneX, stoneY), White)))
                    case _ => throw IllegalArgumentException("Not a correct owner")
                  
                else 
                  val move = value.strOpt
                  if move.isDefined then
                    move.get match
                      case "Pass" => Event.Playing(Pass)
                      case "Resign" => Event.Playing(Resign)
                      case "NoMove" => Event.Playing(NoMove)
                      case _ => throw IllegalArgumentException("Not a correct move in playing event")
                  else throw IllegalArgumentException("No move in playing event")
          else throw IllegalArgumentException("Not a playing event")
        }

  object viewsFormatting extends WireFormat[View]:

    override def encode(v: View): Value =
      v match
        case View.Playing(state) => Obj(("PlayingView", encodeState(state)))
      

    def encodeState(state: PlayingView): Value = 
      val set = state.settings
      val viewingPlayer = state.viewingPlayer
      val otherPlayer = state.otherPlayer
      Obj(("Width", Num(set.width)), 
      ("Height", Num(set.height)), 
      ("GameMode", Str(set.gameMode.toString())), 
      ("Id1", Str(viewingPlayer.userId)),
      ("capturedStones1", Num(viewingPlayer.capturedStones)),
      ("Color1", Str(viewingPlayer.color.toString())),
      ("Id2", Str(otherPlayer.userId)),
      ("capturedStones2", Num(otherPlayer.capturedStones)),
      ("Color2", Str(otherPlayer.color.toString())),
      ("TurnTo", Str(state.playerThatMustPlay.toString())),
      ("Stones", encodeStones(state.stones)), 
      ("Played", encodeMove(state.lastPlayedMove)),
      ("Hidden", encodeTerritory(state.hiddenTerritory)))

    def encodeStones(stones: Seq[Stone]): Value = 
      val end = stones.flatMap(stone => Seq(Num(stone.coordinates.x), Num(stone.coordinates.y), Str(stone.owner.toString())))
      Arr(ArrayBuffer.from(end))

    def encodeTerritory(hidden: Option[Seq[Coordinates]]): Value =
      hidden match
        case None => Str("None")
        case Some(coords) => Arr(ArrayBuffer.from(coords.flatMap(coord => Seq(Num(coord.x), Num(coord.y)))))
  

    def decodeGameMode(s: String): GameMode = 
      s match
        case "Normal" => GameMode.Normal
        case "FogOfWar" => GameMode.FogOfWar
        case _ => throw IllegalArgumentException("not a correct gameMode")

    def decodeColor(s: String): PlayerColor =
      s match
        case "White" => White
        case "Black" => Black
        case _ => throw IllegalArgumentException("Not a correct color")
    
    def decodeStones(arr: ArrayBuffer[Value]): Seq[Stone] =
      val coordinates = arr.flatMap(x => if x.numOpt.isDefined then Some(x.num.toInt) else None).toSeq
      val coords = if coordinates.isEmpty then Seq[Coordinates]() else getCoords(coordinates)
      val stones = arr.toSeq.flatMap(x => if x.strOpt.isDefined then Some(x.str) else None).map(x => decodeColor(x))
      coords.zip(stones).map(x => Stone(x._1, x._2))

    def getCoords(coordinates: Seq[Int]): Seq[Coordinates] =
      coordinates match
        case hd1::hd2::tl => Coordinates(hd1,hd2) +: getCoords(tl)
        case _ => Nil

    def decodeMove(json: Value): Move = 
      if json.strOpt.isDefined then
          json.str match
            case "Pass" =>Pass
            case "Resign" => Resign
            case "NoMove" => NoMove
            case _ => throw IllegalArgumentException("Not a correct move")
      else
        val move = json.obj("PlayStone").obj
        val x = move("StoneX").num.toInt
        val y = move("StoneY").num.toInt
        val owner = decodeColor(move("owner").str)
        PlayStone(Stone(Coordinates(x,y), owner))
  
    def decodeTerritory(json: Value): Option[Seq[Coordinates]] = 
      if json.strOpt.isDefined then None
      else Some(getCoords(json.arr.map(x => x.num.toInt).toSeq))

    override def decode(json: Value): Try[View] =
      Try {
        val obj = json.objOpt
        if obj.isDefined then
          val state = obj.get("PlayingView").obj
          val width = state("Width").num.toInt
          val height = state("Height").num.toInt
          val gameMode = decodeGameMode(state("GameMode").str)
          val userId1 = state("Id1").str
          val userId2 = state("Id2").str
          val capturedStones1 = state("capturedStones1").num.toInt
          val capturedStones2 = state("capturedStones2").num.toInt
          val color1 = decodeColor(state("Color1").str)
          val color2 = decodeColor(state("Color2").str)
          val playerThatMustPlay = decodeColor(state("TurnTo").str)
          val stones = decodeStones(state("Stones").arr)
          val lastPlayedMove = decodeMove(state("Played"))
          val hidden = decodeTerritory(state("Hidden"))
          View.Playing(PlayingView(GameSettings(width, height, gameMode), 
          Player(userId1, capturedStones1, color1), 
          Player(userId2, capturedStones2, color2),
          playerThatMustPlay,
          stones,
          lastPlayedMove,
          hidden))
        else throw  IllegalArgumentException("Not a view encoded")
      }
  
    

      

  val eventFormat: cs214.webapp.WireFormat[apps.ul2025app124.Event] = eventsFormatting
  val viewFormat: cs214.webapp.WireFormat[apps.ul2025app124.View] = viewsFormatting