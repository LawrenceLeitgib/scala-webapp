package memory

import scala.util.{Failure, Success, Try}

import cs214.webapp.*
import cs214.webapp.wires.*
import cs214.webapp.exceptions.DecodingException
import PhaseView.*
import CardView.*
import StateView.*

object MemoryWire extends AppWire[MemoryEvent, MemoryView]:
  import MemoryEvent.*
  import MemoryView.*
  import ujson.*

  override object eventFormat extends WireFormat[MemoryEvent]:
    override def encode(event: MemoryEvent): Value = 
      event match
        case Toggle(cardId: Int) => Obj("Toggle"->Num(cardId))
        case FlipSelected => Obj("FlipSelected"->Num(0))

    override def decode(js: Value): Try[MemoryEvent] = 
      Try{
      val toggle= js.obj.get("Toggle")
      toggle match
        case Some(value) => Toggle(value.num.toInt)
        case None => if(js.obj.get("FlipSelected").get==Num(0)) then FlipSelected
                  else throw new IllegalArgumentException
      }

    
  override object viewFormat extends WireFormat[MemoryView]:
    val mapForScoreView = new MapWire(StringWire,new SeqWire(StringWire))
    val seqForCard = new SeqWire(CardViewWire)
    object ViewWire extends WireFormat[PhaseView]:
      def encode(phase: PhaseView): Value = 
        phase match
            case SelectingCards => Str("SelectingCards")
            case CardsSelected => Str("CardsSelected")
            case Waiting => Str("Waiting")
            case GoodMatch => Str("GoodMatch")
            case BadMatch =>Str("BadMatch")
      def decode(js: ujson.Value): Try[PhaseView] =
        Try{
        js match
          case Str("SelectingCards") =>SelectingCards
          case Str("CardsSelected") =>CardsSelected
          case Str("Waiting") =>Waiting
          case Str("GoodMatch") =>GoodMatch
          case Str("BadMatch") =>BadMatch 
          case _ => throw new IllegalArgumentException()
        }
    
    object CardViewWire extends WireFormat[CardView]:
      def encode(card: CardView): Value = 
        card match
          case FaceDown => Str("FaceDown")
          case Selected =>Str("Selcted")
          case FaceUp(card) =>Obj("FaceUp"->card)
          case AlreadyMatched(card) =>Obj("AlreadyMatched"->card)
        
        
      def decode(js: ujson.Value): Try[CardView] =
        Try{
          js match
            case Str("FaceDown") =>FaceDown
            case Str("Selcted") =>Selected
            case Obj(value)=>
              val v1=value.get("FaceUp")
              if(v1!=None) then FaceUp(v1.get.str)
              else 
                val v2=value.get("AlreadyMatched")
                if(v2!=None) then AlreadyMatched(v2.get.str)
                else throw new IllegalArgumentException()
            case _ => throw new IllegalArgumentException()
        }

    override def encode(v: MemoryView): Value =
      val stateView = v.stateView match
        case Playing(phase, currentPlayer, board) => Obj("playing" ->
          Obj("phase"->ViewWire.encode(phase),
              "currentPlayer"->StringWire.encode(currentPlayer),
              "board"->seqForCard.encode(board)))
        case Finished(winnerIds) => 
          Obj("finish"->(new SetWire(StringWire)).encode(winnerIds))
      
      Obj("stateView"->stateView,"scoresView"->mapForScoreView.encode(v.alreadyMatched))
      
      
      
    override def decode(js: Value): Try[MemoryView] =
      Try{      
        val playing= js.obj.get("stateView").get.obj.get("playing")
        val scoreView =mapForScoreView.decode(js.obj.get("scoresView").get)
        playing match
          case Some(value) => 
            val phase = ViewWire.decode(value.obj.get("phase").get)
            val currentPlayer = StringWire.decode(value.obj.get("currentPlayer").get)
            val board = seqForCard.decode(value.obj.get("board").get)
            val stateView = Playing(phase.get,currentPlayer.get,board.get)
            MemoryView(stateView,scoreView.get)
          case None => 
            val finish= js.obj.get("stateView").get.obj.get("finish")
            finish match
              case Some(value) => MemoryView(Finished(((new SetWire(StringWire)).decode(value)).get),scoreView.get)
              case None => throw new IllegalArgumentException

      }
 


      
      

