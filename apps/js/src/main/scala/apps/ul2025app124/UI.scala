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
                case View.Playing(state) => renderPlaying(state)
                case View.CreatingGame(isGameCreator) => renderCreatingGame(isGameCreator)
                case View.SelectingDeadStones(state) => renderSelecting(state)
                case View.GameFinished(state) => renderGameFinished(state)
        )

    def renderPlaying(state: PlayingView) =
        baseLayout(
            makeBoard(
                state.settings.width,
                state.settings.height)(
                playingViewOnClick(state),
                playingViewStack(state)
            ),
            vbox(
                makeCardPlaying(state.viewingPlayer, state.playerThatMustPlay, true),
                makeCardPlaying(state.otherPlayer, state.playerThatMustPlay, false),
                centerContent(
                    hbox(
                        centerPadding("0px", "10px", "0px", "10px")(
                            niceButton("Pass", () => {
                                dom.console.log(s"Clicked pass")
                                if state.viewingPlayer.color == state.playerThatMustPlay then
                                    sendEvent(Event.Playing(Move.Pass))
                            })
                        ),
                        centerPadding("0px", "10px", "0px", "10px")(
                            niceButton("Resign", () => {
                                dom.console.log(s"Clicked resign")
                                if state.viewingPlayer.color == state.playerThatMustPlay then
                                    sendEvent(Event.Playing(Move.Resign))
                            })
                        )
                    )
                )
            )
        )

    def renderSelecting(state: SelectingStonesView) =
        baseLayout(
            makeBoard(
                state.settings.width,
                state.settings.height)(
                selectingViewOnClick(state),
                selectingViewStack(state)
            ),
            vbox(
                makeCardSelecting(state.viewingPlayer),
                makeCardSelecting(state.otherPlayer),
                centerContent(
                    hbox(
                        centerPadding("0px", "10px", "0px", "10px")(
                            niceButton("Accept stones", () => {
                                dom.console.log(s"Clicked accept stones")
                                sendEvent(Event.markingAliveOrDead(MarkingMove.Agree))
                            })
                        ),
                        centerPadding("0px", "10px", "0px", "10px")(
                            niceButton("Return to play", () => {
                                dom.console.log(s"Clicked return to play")
                                sendEvent(Event.markingAliveOrDead(MarkingMove.Disagree))
                            })
                        )
                    )
                )
            )
        )

    def renderGameFinished(state: finishedGameView) =
        val winner = state.winner match
            case PlayerColor.Black => "Black"
            case PlayerColor.White => "White"
        
        baseLayout(
            makeBoard(
                state.settings.width,
                state.settings.height)(
                gameFinishedViewOnClick,
                gameFinishedStack(state)
            ),
            vbox(
                makeCardFinished(state.viewingPlayer),
                makeCardFinished(state.otherPlayer),
                centerContent(
                    hbox(
                        centerPadding("0px", "10px", "0px", "10px")(
                            niceButton("New game", () => {
                                dom.console.log(s"Clicked on new game")
                                sendEvent(Event.playAgain)
                            })
                        ),
                        centerPadding("0px", "10px", "0px", "10px")(
                            h1(s"${winner} wins!")
                        ),                      
                    )
                )
            )
        )

    def baseLayout(board: Frag, info: Frag) =
        hsplit(
            0.7,
            centerContent(
                board
            ),
            centerPadding("0px", "0px", "0px", "40px")(
                info
            )
        )

    def renderCreatingGame(isGameCreator: Boolean) =
        if !isGameCreator then 
            centerContent:
                h1("Waiting for other player to create a game...")
        else
            centerPadding("40px", "40px", "40px", "40px"):
                vbox(
                    panel(
                        vbox(
                            hSplitFill(
                                "50px",
                                label(`for` := "width", "Width:"),
                                input(id := "width", `type` := "number", value := "9", min := "5", max := "50")
                            ),
                            hSplitFill(
                                "50px",
                                label(`for` := "height", "Height:"),
                                input(id := "height", `type` := "number", value := "9", min := "5", max := "50")
                            ),
                            hSplitFill(
                                "50px",
                                label(`for` := "mode", "Game Mode:"),
                                select(id := "mode",
                                    option(value := "normal", "Normal"),
                                    option(value := "fog", "Fog of War")
                                ),
                            ),
                            hSplitFill(
                                "50px",
                                label(`for` := "color", "I play as:"),
                                select(id := "color",
                                    option(value := "black", "Black"),
                                    option(value := "white", "White")
                                ),
                            ),
                            hSplitFill(
                                "50px",
                                label(`for` := "handicap", "Handicap (number of stones, in favor of black):"),
                                input(id := "handicap", `type` := "number", value := "0", min := "0", max := "50")
                            ),
                            hSplitFill(
                                "50px",
                                label(`for` := "komi", "Komi:"),
                                input(
                                    id := "komi",
                                    `type` := "number",
                                    step := "0.5",
                                    value := "6.5",
                                )
                            ),
                        )
                    ),
                    limitedBox("400px", "50px"):
                        niceButton("Start game", { () =>
                            val width: Int = dom.document.getElementById("width").asInstanceOf[dom.html.Input].value.toInt
                            val height: Int = dom.document.getElementById("height").asInstanceOf[dom.html.Input].value.toInt
                            val komi: Double = dom.document.getElementById("komi").asInstanceOf[dom.html.Input].value.toDouble
                            val handicap: Int = dom.document.getElementById("handicap").asInstanceOf[dom.html.Input].value.toInt
                            val mode: GameMode = dom.document.getElementById("mode").asInstanceOf[dom.html.Select].value match
                                case "normal" => GameMode.Normal
                                case "fog" => GameMode.FogOfWar
                            val wantsToBeColor: PlayerColor =  dom.document.getElementById("color").asInstanceOf[dom.html.Select].value match
                                case "black" => PlayerColor.Black
                                case "white" => PlayerColor.White

                            dom.console.log("=== Game Settings Submitted ===")
                            dom.console.log(s"Width: $width")
                            dom.console.log(s"Height: $height")
                            dom.console.log(s"Komi: $komi")
                            dom.console.log(s"Handicap: $handicap")
                            dom.console.log(s"Mode: $mode")
                            dom.console.log(s"Preferred Color: $wantsToBeColor")
                            dom.console.log("==============================")

                            sendEvent(
                                Event.FormComplete(
                                    handicap,
                                    komi = komi, 
                                    GameSettings(
                                        width,
                                        height,
                                        mode,
                                        komi
                                    ), 
                                    wantsToBeColor = wantsToBeColor
                                )
                            )
                        })
                )

    def playingViewStack(state: PlayingView): (x: Int, y: Int) => Frag =
        // currying to compute the map only once
        val width = state.settings.width
        val height = state.settings.height
        val stones: Map[Coordinates, PlayerColor] = state.stones.map(s => (s.coordinates, s.owner)).toMap
        val hidden: Set[Coordinates] = state.hiddenTerritory.getOrElse(Seq.empty).toSet
        (x, y) =>
            val shouldShow: Boolean = state.settings.gameMode == GameMode.Normal 
                || !hidden.contains(Coordinates(x, y))
            if shouldShow then
                stack(
                    drawIntersection(x, y, width, height),
                    drawStone(stones, x, y),
                    drawLastMove(state.lastPlayedMove, x, y),
                )
            else 
                stack(
                    drawIntersection(x, y, width, height),
                    img(
                        cls := "intersection",
                        src := s"/static/fog.png",
                        alt := "fog",
                    ),
                )

    def selectingViewStack(state: SelectingStonesView): (x: Int, y: Int) => Frag =
        // currying to compute the map only once
        val width = state.settings.width
        val height = state.settings.height
        val aliveStone: Map[Coordinates, PlayerColor] = state.aliveStone.map(s => (s.coordinates, s.owner)).toMap
        val deadStones: Map[Coordinates, PlayerColor] = state.deadStones.map(s => (s.coordinates, s.owner)).toMap
        (x, y) =>
            stack(
                drawIntersection(x, y, width, height),
                selectingDrawStone(aliveStone, deadStones, x, y),
            )

    def gameFinishedStack(state: finishedGameView): (x: Int, y: Int) => Frag =
        // currying to compute the map only once
        val width = state.settings.width
        val height = state.settings.height
        val stones: Map[Coordinates, PlayerColor] = state.stones.map(s => (s.coordinates, s.owner)).toMap
        (x, y) =>
            stack(
                drawIntersection(x, y, width, height),
                drawStone(stones, x, y),
            )

    def playingViewOnClick(state: PlayingView): (x: Int, y: Int) => Unit = 
        (x, y) => 
            dom.console.log(s"Clicked at ($x, $y),  in playing state")
            if state.viewingPlayer.color == state.playerThatMustPlay then
                sendEvent(Event.Playing(Move.PlayStone(Stone(Coordinates(x, y), state.playerThatMustPlay))))

    def selectingViewOnClick(state: SelectingStonesView): (x: Int, y: Int) => Unit = 
        val allStones = state.deadStones ++ state.aliveStone
        val coordToColor: Map[Coordinates, PlayerColor] = allStones.map(s => (s.coordinates, s.owner)).toMap
        (x, y) => 
            val coord = Coordinates(x, y)
            dom.console.log(s"Clicked at ($x, $y), in selecting state")
            // if the player clicks on an intersection whitout a stone,
            // then it's fine to return a stone of any color as the backend
            // will realize that this stone is not part of the board
            sendEvent(Event.markingAliveOrDead(MarkingMove.markStone(
                    Stone(coord, coordToColor.getOrElse(coord, PlayerColor.Black))
                )))

    def gameFinishedViewOnClick: (x: Int, y: Int) => Unit = 
        (x, y) =>
            dom.console.log(s"Clicked at ($x, $y), in game finished, so no event lol")
                    

    def makeBoard(width: Int, height: Int)(onClick: (x: Int, y: Int) => Unit, stackMaker: (x: Int, y: Int) => Frag) =
        val tallStyle = s"height: 90%; aspect-ratio: $width / $height;"
        val wideStyle = s"width: 90%; aspect-ratio: $width / $height;"

        div(
            cls := "board",
            style := (if width.toDouble/height > 25.0/13.0 then wideStyle else tallStyle),
            div(
                style := s"display: grid; grid-template-columns: repeat($width, 1fr); grid-template-rows: repeat($height, 1fr); width: 100%; aspect-ratio: $width / $height; gap: 0px;",

                for 
                    y <- 0 until height
                    x <- 0 until width
                yield
                    div(
                        onclick := { () => 
                            onClick(x, y)
                        },
                        stackMaker(x, y)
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

    def selectingDrawStone(aliveStones: Map[Coordinates, PlayerColor], deadStones: Map[Coordinates, PlayerColor],
        x: Int, y: Int): Frag =
        val (color, opacity, hasSome): (PlayerColor, String, Boolean) = 
            (aliveStones.get(Coordinates(x, y)), deadStones.get(Coordinates(x, y))) match
                case (Some(c), _) => (c, "1", true)
                case (_, Some(c)) => (c, "0.5", true)
                case _ => (PlayerColor.Black, "1", false) // color and opacity are placholders
        if !hasSome then
            frag()
        else
            val image: String = color match
                case PlayerColor.Black => "black"
                case PlayerColor.White => "white"

            img(
                cls := "stone",
                src := s"/static/${image}_stone.png",
                alt := "stone",
                style := s"opacity: ${opacity};"
            )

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


    def makeCardPlaying(player: Player, playerThatMustPlay: PlayerColor, isTopCard: Boolean): Frag = 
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
                            span(style := textStyle, player.userId),
                            span(style := textStyle, s"Stone captured: ${player.capturedStones}")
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

    def makeCardSelecting(player: PlayerSelecting): Frag = 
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
                            span(style := textStyle, player.userId),
                            span(style := textStyle, s"Stone captured: ${player.capturedStones}")
                        ),
                        centerPadding("5px", "5px", "5px", "5px"){
                            if player.hasValidated then
                                h1(style := textStyle, "Validated ️✅")
                            else
                                h1(style := textStyle, "Pending...")
                        }
                    )
                )
            )
        )

    def makeCardFinished(player: PlayerScore): Frag = 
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
                            span(style := textStyle, player.userId),
                            span(style := textStyle, s"Stone captured: ${player.capturedStones}"),
                            span(style := textStyle, s"Territory: ${player.territory}"),
                        ),
                        centerPadding("5px", "5px", "5px", "5px"){
                                h1(style := textStyle, s"Score: ${player.totalScore}")
                        }
                    )
                )
            )
        )

    def panel(content: Frag): Frag =
        div(
            cls := "panel",
            style := """
            background: white;
            border-radius: 12px;
            box-shadow: 0 4px 12px rgba(0,0,0,0.1);
            padding: 24px;
            max-width: 600px;
            width: 90%;
            margin: 0 auto;
            """,
            centerContent(content)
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

    def vboxGap(gap: String = "4px")(content: Frag*): Frag =
        div(style := s"display: flex; flex-direction: column; gap: $gap;",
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

    def hSplitFill(height: String, left: Frag, right: Frag): Frag =
        div(
            style := s"display: grid; grid-template-columns: auto 1fr auto; width: 100%; height: $height; align-items: center;",
            
            div(left),
            div(),
            div(right)
        )

    def limitedBox(maxWidth: String, maxHeight: String)(content: Frag): Frag =
        div(
            style := s"""
            max-width: $maxWidth;
            max-height: $maxHeight;
            width: 100%;
            height: 100%;
            display: flex;
            justify-content: center;
            align-items: center;
            margin: 0 auto;
            """,
            content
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
        |  border-radius: 20px;
        |}
        |.whitecard {
        |  background: linear-gradient(to right, #FFFFFF 0%, #B7B7B7 100%, #5E5E5E 100%);
        |  border: 3px solid black;
        |  width: 100%;
        |  border-radius: 20px;
        |}
        |
        |.board {
        |  background-color: gold; 
        |  position: relative; 
        |  display: flex; 
        |  justify-content: center; 
        |  align-items: center;
        |}
        |
        |
        |.mask {
        |  background: rgba(0, 0, 0, 0.4);
        |  width: 100%;
        |  height: 100%;
        |}
        |""".stripMargin