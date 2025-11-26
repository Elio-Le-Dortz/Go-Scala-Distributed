package apps.ul2025app124

import cs214.webapp.AppWire

object Wire extends AppWire[Event, View]:
  import Event.*
  import View.*
  import ujson.*

  val eventFormat: cs214.webapp.WireFormat[apps.ul2025app124.Event] = ???
  val viewFormat: cs214.webapp.WireFormat[apps.ul2025app124.View] = ???