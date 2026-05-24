package memory

import scala.util.{Try, Random}

import ujson.Value

import cs214.webapp.*
import cs214.webapp.messages.*
import cs214.webapp.exceptions.*
import cs214.webapp.server.WebServer

import memory.*
import MemoryStateEnum.*
import PhaseView.*

// Feel free to tweak this value!
private val SHOW_CARDS_PAUSE_MS = 2500

object MemoryStateMachine extends cs214.webapp.StateMachine[MemoryEvent, MemoryState, MemoryView]:

  val name: String = "memory"
  val wire = MemoryWire

  def Deck(cards: String): Vector[String] =
    cards.strip.split(" +").to(Vector)

  val DECKS: Map[String, Vector[String]] = Map(
    "Simple" -> Deck("""
      💫 ⭐️
    """),
    "Stars" -> Deck("""
      💫 ⭐️ 🌟 ✨ ☀️
    """),
    "Animals" -> Deck("""
      🐵 🐒 🦍 🦧 🐶 🐕 🦮 🐕‍🦺
      🐩 🐺 🦊 🦝 🐱 🐈 🐈‍⬛ 🦁
      🐯 🐅 🐆 🐴 🫎 🫏 🐎 🦄
      🦓 🦌 🦬 🐮 🐂 🐃 🐄 🐷
      🐖 🐗 🐽 🐏 🐑 🐐 🐪 🐫
      🦙 🦒 🐘 🦣 🦏 🦛 🐭 🐁
      🐀 🐹 🐰 🐇 🐿️ 🦫 🦔 🦇
      🐻 🐻‍❄️ 🐨 🐼 🦥 🦦 🦨 🦘
      🦡
    """),
    "Birds" -> Deck("""
      🦃 🐔 🐓 🐣 🐤 🐥 🐦 🐧
      🕊️ 🦅 🦆 🦢 🦉 🦤 🪶 🦩
      🦚 🦜 🪽 🐦‍⬛ 🪿
    """),
    "Marine & Reptiles" -> Deck("""
      🐸 🐊 🐢 🦎 🐍 🐲 🐉 🦕
      🦖 🐳 🐋 🐬 🦭 🐟 🐠 🐡
      🦈 🐙 🐚 🪸 🪼 🦀 🦞 🦐
      🦑 🦪
    """),
    "Bugs" -> Deck("""
      🐌 🦋 🐛 🐜 🐝 🪲 🐞 🦗
      🪳 🕷️ 🕸️ 🦂 🦟 🪰 🪱 🦠
    """),
    "Plants" -> Deck("""
      💐 🌸 💮 🪷 🏵️ 🌹 🥀 🌺
      🌻 🌼 🌷 🪻 🌱 🪴 🌲 🌳
      🌴 🌵 🌾 🌿 ☘️ 🍀 🍁 🍂
      🍃 🍄 🪨 🪵
    """),

    "food" -> Deck("""
      🍇 🍈 🍉 🍊 🍋 🍌 🍍 🥭 🍎 🍏 🍐 🍑 🍒 🍓 🫐 🥝 🍅 🫒 🥥 🥑
      🍆 🥔 🥕 🌽 🌶 🫑 🥒 🥬 🥦 🧄 🧅 🥜 🫘 🌰 🫚 🫛 🍞 🥐 🥖 🫓 
      🥨 🥯 🥞 🧇 🧀 🍖 🍗 🥩 🥓 🍔 🍟 🍕 🌭 🥪 🌮 🌯 🫔 🥙 🧆 🥚
      🍳 🥘 🍲 🫕 🥣 🥗 🍿 🧈 🧂 🥫 🍝 🍱 🍘 🍙 🍚 🍛 🍜 🍠 🍢 🍣 
      🍤 🍥 🥮 🍡 🥟 🥠 🥡 🍦 🍧 🍨 🍩 🍪 🎂 🍰 🧁 🥧 🍫 🍬 🍭 🍮 
      🍯 🍼 🥛 ☕ 🫖 🍵 🍶 🍾 🍷 🍸 🍹 🍺 🍻 🥂 🥃 🫗 🥤 🧋 🧃 🧉 
      🥢 🍽 🍴 🥄 🔪 🫙 🏺
       """)
  )

  // Use any strings you want here — the tests don't check for these specific emoji
  val CARDS: Vector[String] = DECKS("Birds")

  /** Creates a new application state. */
  override def init(clients: Seq[UserId]): MemoryState =
    PlayingState(Random.shuffle(CARDS++CARDS),Seq.empty,Seq.empty,Set.empty,clients.map(id=>(id,Seq.empty)).toMap,clients,0)

  override def transition(state: MemoryState)(userId: UserId, event: MemoryEvent): Try[Seq[Action[MemoryState]]] =
    Try{
      state match
        case PlayingState(board,selected,faceUp,alreadyMatched, scoresView, users, turn) => 
          if(isOver(board,alreadyMatched)) then throw new IllegalMoveException("the game is finished")
          else if(users(turn)!=userId) then throw new NotYourTurnException
          else event match
            case MemoryEvent.Toggle(cardId) =>
              val newSlected =if(selected.contains(cardId)) then selected.filter(s => s!=cardId)
                              else if(selected.length<2) then selected.appended(cardId)
                              else throw new IllegalMoveException("too many card selected")
              Seq(Action.Render(PlayingState(board,newSlected,faceUp,alreadyMatched,scoresView,users,turn)))
            case MemoryEvent.FlipSelected =>
              if(selected.length !=2) then throw new IllegalMoveException("not the good amount of card selected")
              else if(board(selected(0))==board(selected(1))) then 
                  val newScoreView=scoresView.updated(userId,scoresView(userId):+board(selected(0)):+board(selected(1)))
                  Seq(
                  Action.Render(PlayingState(board,Seq(),selected,alreadyMatched,scoresView,users,turn)),
                  Action.Pause(4000),
                  Action.Render(PlayingState(board,Seq(),Seq(),alreadyMatched+selected(0)+selected(1),newScoreView,users,turn)))
              else Seq(
                Action.Render(PlayingState(board,Seq(),selected,alreadyMatched,scoresView,users,(turn+1)%(users.length))),
                Action.Pause(4000),
                Action.Render(PlayingState(board,Seq(),Seq(),alreadyMatched,scoresView,users, (turn+1)%(users.length))))

      
    }

  override def project(state: MemoryState)(userId: UserId): MemoryView =
    state match
      case PlayingState(board, selected,faceUp, alreadyMatched,scoresView, users, turn) => 
        MemoryView(findStateView(state)(userId),scoresView)
      
    
    
  def findStateView(state: MemoryState)(userId: UserId):StateView =
    state match
      case PlayingState(board,selected,faceUp, alreadyMatched, scoresView,users, turn) => 
        if isOver(board,alreadyMatched) then StateView.Finished(findWinner(scoresView))
        else 
          val phaseView = 
            if(faceUp.length==2) then
              if(board(faceUp(0))==board(faceUp(1))) then GoodMatch
              else BadMatch
            else if(users(turn)==userId && selected.length==2) then CardsSelected
            else if(users(turn)==userId) then SelectingCards
            else Waiting
          StateView.Playing(phaseView,users(turn),(0 until board.length).map(i=>
            if selected.contains(i) then CardView.Selected 
            else if faceUp.contains(i) then CardView.FaceUp(board(i))
            else if alreadyMatched.contains(i) then CardView.AlreadyMatched(board(i))
            else CardView.FaceDown
          ))
        
        

  def isOver(board:Vector[String],alreadyMatched: Set[Int]) : Boolean= alreadyMatched.size==board.length 
  def findWinner(scoresView: ScoresView): Set[UserId]= 
    val a= scoresView.map((k,v)=>(k,v.length)).toSeq
    val sorted= a.sortBy((_,l) => -l)
    val first = sorted(0)._2
    sorted.takeWhile((s,l)=>l==first).map((s,l)=>s).toSet




// Server registration magic
class register:
  WebServer.register(MemoryStateMachine)
