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


  override protected def render(userId: UserId, view: View): Frag = ???

  override val wire: AppWire[Event, View] = Wire

  // Your implementation...