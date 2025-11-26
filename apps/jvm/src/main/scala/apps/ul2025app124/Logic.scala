package apps
package ul2025app124

import cs214.webapp.*
import ujson.Value
import scala.util.Try

class Logic extends server.StateMachine[Event, State, View]:

  val appInfo: AppInfo = AppInfo(
    id = "ul2025app124",
    name = "Go",
    description = "A simple Go webapp",
    year = 2025
  )

  override val wire = ul2025app124.Wire
  

  override def init(clients: Seq[UserId]): State = ???

  override def project(state: State)(userId: UserId): View = ???

  override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] = ???

      
    
        
      
    


