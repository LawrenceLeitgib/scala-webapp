package tictactoe

import ujson.*
import scala.util.{Failure, Success, Try}

import cs214.webapp.wires.*
import cs214.webapp.exceptions.DecodingException
import cs214.webapp.{AppWire, WireFormat, UserId}
import upickle.core.LinkedHashMap

object TicTacToeWire extends AppWire[TicTacToeEvent, TicTacToeView]:
  import TicTacToeEvent.*
  import TicTacToeView.*

  override object eventFormat extends WireFormat[TicTacToeEvent]:
    override def encode(t: TicTacToeEvent): Value =
      t match
        case Move(x, y) => Obj("x"->Num(x),"y"->Num(y))
        

    override def decode(json: Value): Try[TicTacToeEvent] =
      Try {
        val x=json.obj.get("x").get
        val y=json.obj.get("y").get
        Move(x.num.toInt,y.num.toInt)
      }
      

  override object viewFormat extends WireFormat[TicTacToeView]:

    def encode(t: TicTacToeView): Value =
      t match
        case Playing(board, yourTurn) => 
          val boardUjson=board.matrix.map(row => row.map( s=> s match
            case None => Null
            case Some(value)=> Str(value)
          ))
          Obj("board"->boardUjson,"turn"-> Bool(yourTurn))

        case Finished(winner) => 
          Obj("winner"-> (winner match 
            case None => Null
            case Some(value)=> Str(value)))
          
      

    def decode(json: Value): Try[TicTacToeView] =
      Try{
        val value = json.obj
        val winner = value.get("winner")
        winner match
          case Some(Str(userId)) => Finished(Some(userId))
          case Some(Null) => Finished(None)
          case _ =>
            val board = value.get("board").get
            val turn = value.get("turn").get
            val matrixDecoded= getMatrix(board)

            Playing(Board(matrixDecoded),turn.bool)
      }
      
    def getMatrix(vect: Value): Vector[Vector[Option[String]]] =
      val matrix=vect.arr
      matrix.map(row=>
        val rowArr=row.arr
        rowArr.map(col =>
          col match
            case Str(userId)=> Some(userId)
            case Null=> None
            case _ =>throw new IllegalArgumentException()
          ).toVector
      ).toVector