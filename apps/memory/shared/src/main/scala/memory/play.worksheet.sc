import javax.print.attribute.standard.Finishings
import memory.* 
import MemoryEvent.* 
import MemoryWire.* 
import PhaseView.*
import StateView.*
import CardView.*
import MemoryEvent.*

val sv1= Playing(Waiting,"user1",Seq(FaceDown,Selected,FaceDown,FaceUp("C1"),AlreadyMatched("Ads")))
val sv2 = Finished(Set("user1","user2"))

val sc1=Map("user1" -> Seq("C1","C2"),"user2"->Seq("C3"))

val m1= MemoryView(sv2,sc1)

val e1= viewFormat.encode(m1)
val d1 = viewFormat.decode(e1)

val bool1 = d1.get==m1



eventFormat.decode(eventFormat.encode(Toggle(0)))
eventFormat.decode(eventFormat.encode(FlipSelected))
