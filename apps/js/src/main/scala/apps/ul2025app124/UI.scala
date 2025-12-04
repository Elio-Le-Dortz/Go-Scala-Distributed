package apps.ul2025app124

import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import org.scalajs.dom
import scalatags.JsDom.all.*
import scala.scalajs.js.annotation.JSExportTopLevel

@JSExportTopLevel("ul2025app124") // <-- /!\ Important
object UI extends WSClientApp:

  def appId: String = "ul2025app124"
  def uiId: String = "html"


  def init(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element): ClientAppInstance =
    UIInstance(userId, sendMessage, target)

class UIInstance(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element)
    extends WebClientAppInstance[Event, View](userId, sendMessage, target):

    override val wire: AppWire[Event, View] = Wire

    override protected def render(userId: UserId, view: View): Frag =  
        div(
            style := "position: absolute; top: 20vh; left: 0; width: 100vw; height: 80vh; margin: 0; padding: 0;",
            view match
                case View.Playing(state) =>
                    hsplit(
                        0.7,
                        centerContent(makeBoard(state)),
                        centerPadding("0px", "0px", "0px", "40px")(
                            vbox(
                                makeCard(state.viewingPlayer, state.playerThatMustPlay, true),
                                makeCard(state.otherPlayer, state.playerThatMustPlay, false),
                                centerContent(
                                    hbox(
                                        centerPadding("0px", "10px", "0px", "10px")(
                                        niceButton("Pass", () => {
                                            dom.console.log(s"Clicked pass")
                                            sendEvent(Event.Playing(Move.Pass))
                                        })
                                        ),
                                        centerPadding("0px", "10px", "0px", "10px")(
                                        niceButton("Resign", () => {
                                            dom.console.log(s"Clicked resign")
                                            sendEvent(Event.Playing(Move.Resign))
                                        })
                                        )
                                    )
                                )
                            )
                        )
                    )
                case _ => ???
        )

    def makeBoard(state: PlayingView) =
        val width = state.settings.width
        val height = state.settings.height
        val stones: Map[Coordinates, PlayerColor] = state.stones.map(s => (s.coordinates, s.owner)).toMap
        div(
            style := s"""  height: 90%; aspect-ratio: $width / $height; background-color: gold; 
            position: relative; display: flex; justify-content: center; align-items: center;""",
            
            div(
            style := s"display: grid; grid-template-columns: repeat($width, 1fr); grid-template-rows: repeat($height, 1fr); width: 100%; aspect-ratio: $width / $height; gap: 0px;",

            for 
                y <- 0 until height
                x <- 0 until width
            yield
                div(
                    onclick := { () => 
                        dom.console.log(s"Clicked at ($x, $y)")
                        sendEvent(Event.Playing(Move.PlayStone(Stone(Coordinates(x, y), state.playerThatMustPlay))))
                    },
                    stack(
                        drawIntersection(x, y, width, height),
                        drawStone(stones, x, y),
                        drawLastMove(state.lastPlayedMove, x, y)
                    )
                )
            )
        )

    def drawIntersection(x: Int, y: Int, width: Int, height: Int): Frag = 
        val isTop: Boolean = y == 0
        val isBot: Boolean = y == height-1
        val isLeft: Boolean = x == 0
        val isRight: Boolean = x == width-1
        val (image, angle): (String, Int) = (isTop, isBot, isLeft, isRight) match
            case (true, _, true, _) => ("corner", 0)
            case (true, _, _, true) => ("corner", 90)
            case (true, _, _, _) => ("edge", 180)
            case (_, true, true, _) => ("corner", 270)
            case (_, true, _, true) => ("corner", 180)
            case (_, true, _, _) => ("edge", 0)
            case (_, _, true, _) => ("edge", 90)
            case (_, _, _, true) => ("edge", 270)
            case _ => ("cross", 0)

            img(
                cls := "intersection",
                src := s"/static/${image}.png",
                alt := "intersection",
                style := s"transform: rotate(${angle}deg);",
            )

    def drawStone(stones: Map[Coordinates, PlayerColor], x: Int, y: Int): Frag =
        stones.get(Coordinates(x, y)) match
            case Some(color) => 
                val image: String = color match
                    case PlayerColor.Black => "black"
                    case PlayerColor.White => "white"
                    img(
                        cls := "stone",
                        src := s"/static/${image}_stone.png",
                        alt := "stone"
                    )
            case None => div()

    def drawLastMove(stones: Move, x: Int, y: Int): Frag =
        stones match
            case Move.PlayStone(stone) =>
                if stone.coordinates == Coordinates(x, y) then
                    val color: String = stone.owner match
                    case PlayerColor.Black => "white"
                    case PlayerColor.White => "black"
                    div(
                    cls := "lastmove",
                    style := s"border: 5px solid ${color};"
                    )
                else div()
            case _ => div()

    def makeCard(player: Player, playerThatMustPlay: PlayerColor, isTopCard: Boolean): Frag = 
        val (color, textColor): (String, String) = player.color match
            case PlayerColor.Black => ("black", "white")
            case PlayerColor.White => ("white", "black")
        val textStyle: String = s"color: ${textColor};"
        centerPadding("20px", "20px", "20px", "20px")(
            div(
                cls := s"${color}card",

                centerPadding("5px", "20px", "5px", "20px")(
                    hsplit(
                        0.7,
                        vbox(
                            h1(style := textStyle, player.userId),
                            h1(style := textStyle, s"Stone captured: ${player.capturedStones}")
                        ),
                        centerPadding("5px", "5px", "5px", "5px"){
                            (player.color == playerThatMustPlay, isTopCard) match
                            case (true, true) => h1(style := textStyle, "Your turn!")
                            case (true, false) => h1(style := textStyle, "Opopent's turn!")
                            case _ => div()
                        }
                    )
                )
            )
        )

    def niceButton(text: String, onClick: () => Unit): Frag = 
    button(
        style := """
        background: #f0f0f0;
        color: #333;
        border: 2px solid #ccc;
        border-radius: 8px;
        padding: 10px 20px;
        font-size: 16px;
        cursor: pointer;
        transition: all 0.2s ease;
        """,
        onmouseover := "this.style.background='#e0e0e0'",
        onmouseout := "this.style.background='#f0f0f0'",
        onclick := onClick,
        text
    )

    def fullscreen(content: Frag): Frag = 
        div(
            cls := "fullscreen",
            content
        )

    def vbox(content: Frag*): Frag =
        div(cls := "vbox",
            for c <- content yield c
        )

    def hbox(content: Frag*): Frag =
        div(cls := "hbox")(
            for c <- content yield c
        )

    def hsplit(t: Float, left: Frag, right: Frag): Frag = 
        div(style := "display: flex; width: 100%; height: 100%;")(
            div(style := s"flex: $t; height: 100%;", left),
            div(style := s"flex: ${1 - t}; height: 100%;", right)
        )

    def vsplit(t: Float, left: Frag, right: Frag): Frag = 
        div(style := "display: flex; width: 100%; height: 100%;  border: 3px solid coral; flex-direction: column;")(
            div(style := s"flex: $t;", left),
            div(style := s"flex: ${1 - t};", right)
        )

    def centerContent(content: Frag): Frag =
        div(cls := "center",
            content
        )

    def stack(children: Frag*): Frag =
        div(cls := "stackparent")(
            for (child <- children) yield 
            div(cls := "stackchild", child)
        )

    def centerPadding(top: String, right: String, bottom: String, left: String)(inner: Frag) = 
        div(
            style := s"padding: $top $right $bottom $left; display: flex; justify-content: center; align-items: center; width: 100%; height: 100%;",
            inner
        )

    override def css: String =
        """| 
        |.test-paragraph {
        |  color: red;
        |  background: yellow;
        |  font-size: 40px;
        |  text-align: center;
        |}
        |.center {
        |  display: flex;
        |  justify-content: center;
        |  align-items: center;
        |  height: 100%;
        |  width: 100%;
        |}
        |.vbox {
        |  display: flex;
        |  flex-direction: column;
        |  align-items: flex-start
        |  height: 100%;
        |  width: 100%;
        |  position: relative;
        |}
        |.hbox {
        |display: flex;
        |flex-direction: row;
        |align-items: flex-start
        |height: 100%;
        |width: 100%;
        |position: relative;
        |}
        |.fullscreen {
        |  width: 100vw;
        |  height: 100vh;
        |  margin: 0;
        |  padding: 0;
        |  box-sizing: border-box;
        |}
        |.stackparent {
        |  position: relative;
        |  width: 100%;
        |  height: 100%;
        |}
        |.stackchild {
        |  position: absolute;
        |  top: 0;
        |  left: 0;
        |  width: 100%; 
        |  height: 100%; 
        |  display: flex; 
        |  justify-content: center;
        |  align-items: center;
        |}
        |.intersection {
        |  position: relatvive;
        |  width: 100%; 
        |  height: 100%; 
        |}
        |.stone {
        |  position: relatvive;
        |  width: 100%; 
        |  height: 100%; 
        |}
        |.lastmove {
        |  width: 50%; 
        |  height: 50%; 
        |  border-radius: 50%; 
        |  background: transparent;"
        |}
        |.blackcard {
        |  background: linear-gradient(to right, #000000 0%, #474747 78%, #5E5E5E 100%);
        |  border: 3px solid white;
        |  width: 100%;
        |  aspect-ratio: 3 / 1;
        |  border-radius: 20px;
        |}
        |.whitecard {
        |  background: linear-gradient(to right, #FFFFFF 0%, #B7B7B7 100%, #5E5E5E 100%);
        |  border: 3px solid black;
        |  width: 100%;
        |  aspect-ratio: 3 / 1;
        |  border-radius: 20px;
        |}
        |""".stripMargin