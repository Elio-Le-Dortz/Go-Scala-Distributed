package apps.ul2025app124

import cs214.webapp.AppWire
import cs214.webapp.*
import cs214.webapp.DecodingException
import scala.util.{Failure, Success, Try}

object Wire extends AppWire[Event, View]:
  import Event.*
  import Move.*
  import View.*
  import ujson.*
  import PlayerColor.*
  
  object eventsFormatting extends WireFormat[Event]:
      override def encode(event: Event): ujson.Value =
        event match
          case Event.Playing(move) => Obj(("Playing", encodeMove(move)))
        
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
    
  val eventFormat: cs214.webapp.WireFormat[apps.ul2025app124.Event] = ???
  val viewFormat: cs214.webapp.WireFormat[apps.ul2025app124.View] = ???