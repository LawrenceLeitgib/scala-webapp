import tictactoe.*
import TicTacToeView.*

val board1= new Board()
val board2= board1.update(0,0,"x")
val view1= Playing(board1,true)
val view2= Playing(board2,true)

val encode =TicTacToeWire.viewFormat.encode(view2)
val decode= TicTacToeWire.viewFormat.decode(encode)
