package Jogo
import Types.*
import com.sun.source.tree.WhileLoopTree

import scala.math.Fractional.Implicits.infixFractionalOps
import scala.math.Integral.Implicits.infixIntegralOps
import scala.math.Numeric.Implicits.infixNumericOps

import scala.collection.parallel.CollectionConverters.*
import scala.collection.parallel.immutable.ParMap

class Game {
  val size =8
  type Coord2D = (Int, Int)
  type Board = ParMap[Coord2D, Stone]
  val inicio =(0,0)
  //guarda o tabuleiro inicial criado logo ao arrancar o jogo
  var Board=iniciaJogo(inicio,ParMap.empty)
  def iniciaJogo(ponto: Coord2D, tabuleiro: Board): Board = {
    val mediana = size/2 -1
    ponto match
      //termina quando já percorrerr todas as linhas
      case (linha,_) if linha == size=> tabuleiro

      //passa para a linha seguinte quando chega ao fim da coluna
      case (linha,coluna) if coluna == size=>
        iniciaJogo((linha+1,0),tabuleiro)

      //salta posições centrais para deixar casa vazia // trata espaços vazios
      case(linha,coluna) if linha == mediana && coluna == mediana => iniciaJogo((mediana, mediana+1), tabuleiro )
      case(linha,coluna) if linha == mediana && coluna == mediana+1 => iniciaJogo((mediana, mediana+2), tabuleiro )

      case (linha, coluna) =>
        //atribui cor alternada conforme a soma das coordenadas
        val pedra = //escolhe a pedra

          if ((linha + coluna) % 2 == 0) Stone.Black
          else Stone.White
        //coloca a pedra atual e avança para a próxima coluna
        iniciaJogo((linha, coluna + 1), tabuleiro + ((linha, coluna) -> pedra))
  }

  def printTabuleiro(tabuleiro: Board, linha:Int, coluna:Int): Unit = {
    if (linha == 0 && coluna == 0) {

      //mostra o topo com letras do tabuleiro
      print("   ")
      imprimeLetras(0)
      //separadores horizontais
      println("  " + ("+---" * size) + "+")
    }
    (linha, coluna) match {
      case (l, _) if l == size => //()
      case (l, c) if c == size =>
        val Novalinha = (linha + 1)
        println("|") // Fecha a borda da direita
        println("  " + ("+---" * size) + "+")
        printTabuleiro(tabuleiro, Novalinha, 0)
      case (l, c) =>
        val linhanova = l+1

        //escreve o número da linha só na primeira coluna
        if (c == 0) print(s"$linhanova ")

        val peca = tabuleiro.get((l, c)) match {
          //trata resto das colunas e objetos
          case Some(Stone.Black) => "B"
          case Some(Stone.White) => "W"
          case None => " "
        }
        print("| ")
        print(peca)
        print(" ")
        printTabuleiro(tabuleiro, linha, coluna + 1)
    }
  }


  def lstOpenCoords(ponto: Coord2D): List[Coord2D] = {
    ponto match
      //devolve lista vazia quando já percorreu o tabuleirotodo
      case (linha, _) if linha == size => Nil

      //nova linha
      case (linha, coluna) if coluna == size =>
        lstOpenCoords((linha + 1, 0))


      case (linha, coluna) =>
        //vai buscar a pedra
        val pedra = Board.get((linha, coluna))
        //verifica se nao esta defenida, se nao estiver é valida, portanto junta a lista o ponto, e recursiva aos proximos
        if (pedra.isEmpty)
          (linha, coluna) :: lstOpenCoords((linha, coluna + 1))
        else {
          // se nao chama so recursvidade sem adicionar a lista até eventualmente chegar ao Nil
          lstOpenCoords((linha, coluna + 1))
        }
  }

  def randomMove(lstOpenCoords: List[Coord2D], rand: MyRandom): (Coord2D, MyRandom) = {
    lstOpenCoords match {
      case _ =>
        //usa um índice aleatório dentro do tamanho da lista
        val length = lstOpenCoords.size
        val (num, newRand) = rand.nextInt(length)

        //retorna jogada random
        (lstOpenCoords(num), newRand.asInstanceOf[MyRandom])
    }
  }
  def play(board:Board, player: Stone,coordFrom:Coord2D,coordTo:Coord2D,lstOpenCoordsdado:List[Coord2D]):(Option[Board],List[Coord2D]) = {

    //confirma peça, destino e distância antes de aplicar a jogada
    if (validaJogador(board, player, coordFrom) && Validarpos(coordTo) && validadistancia(coordFrom, coordTo)) {
      val coordMeio = PecaComida(coordFrom, coordTo)
      board.get(coordMeio) match {

        //remove a peça comida e desloca a peça do jogador
        case Some(stoneMeio) if stoneMeio != player =>
          val novoBoard = board + (coordTo -> player) - coordFrom
          val novoBoardfinal = novoBoard - coordMeio
          Board = novoBoardfinal
          val lista = lstOpenCoords((0, 0))

          (Some(novoBoardfinal), lista)

        //recusa a jogada se a peça de objetivo comer não for a inimiga
        case _ => (None, lstOpenCoordsdado)
      }
    } else {
      //validação geral de falha, em caso de erros desconhecidoss
      (None, lstOpenCoordsdado)
    }
  }

  def PecaComida(Atual:Coord2D, Fim:Coord2D):Coord2D = {
    val (linha1,coluna1) = Atual
    val (linha2, coluna2) = Fim

    //calcula a casa entre atual e fim
    val linhaFinal = (linha1+linha2)/2
    val colunaFinal = (coluna1 + coluna2) / 2

    (linhaFinal,colunaFinal)

  }
  def validadistancia(Atual:Coord2D,Fim:Coord2D):Boolean ={
    val (linha1, coluna1) = Atual
    val (linha2, coluna2) = Fim

    //mede a diferença entre as duas coordenadas
    val linhaFinal = (linha1 - linha2)
    val colunaFinal = (coluna1 - coluna2)

    //podemos fazer o salto vertical de duas casas?
    if(linhaFinal == 2 || linhaFinal == -2 && colunaFinal ==0) true
    else {
      //podemos então fazer o horizontal?
      if(colunaFinal == 2 || colunaFinal == -2 && linhaFinal == 0) true
      else
        false
    }
  }

  def validaJogador(board: Board, player: Stone, coordFrom: Coord2D): Boolean = {
    //verifica se a peça da origem(coordfrom) pertence ao jogador atual
    if (board.get(coordFrom).contains(player))
      true
    else
      false

  }

  def Validarpos(Atual: Coord2D): Boolean = {
    Atual match {
      //bloqueia posições com linha ou coluna negativa && fora do board
      case (linha, coluna) if linha < 0 || coluna < 0 => false
      case (linha, coluna) if linha >= size || coluna >= size => false
      case (_, _)  => {
        val lista = lstOpenCoords((0,0))
        //está  numa casa livre?
        if(lista.contains(Atual))
          true
        else
          false
      }
    }
  }
  def ValidaVizinhos(lstOpenCoords: List[Coord2D], tabuleiro: Board,atual: Coord2D): Boolean = {
    lstOpenCoords match {
      //responde falso se não houver casas livres para testar
      case Nil => false
      case (linha, coluna) :: _ =>
        //posição vizinha ocupada? ou vazia
        if (tabuleiro.get((linha + 1, coluna)).isEmpty) false
        else true
    }
  }

  def playRandomly(board: Board, r: MyRandom, player: Stone, lstOpenCoords: List[Coord2D], f: (List[Coord2D], MyRandom) => (Coord2D, MyRandom)): (Option[Board], MyRandom, List[Coord2D], Option[Coord2D]) = {
    val (atualvazio, rand) = randomMove(lstOpenCoords, r)
    //escolhe uma casa vazia ao acaso para tentar jogar^^
    println(atualvazio)
    atualvazio match {
      case (linha, coluna) => {
        val direcoes = List((-1, 0), (0, 1), (0, -1), (1, 0)) // Cima, Direita, Esquerda, Baixo
        val direcoesValidas = direcoes.filter(d => VaiComerRand(atualvazio, d, player, board))
        println(direcoesValidas)
        if (direcoesValidas.isEmpty) {
          //retira esta casa da lista e tenta outra
          val novasVazias = lstOpenCoords.filterNot(_ == atualvazio)
          if (novasVazias.isEmpty) {
            //termina sem jogada se já não houver casas disponíveis
            (None, rand, lstOpenCoords, None)
          } else {
            //repete o processo até encontrar uma jogada possível
            playRandomly(board, rand, player, novasVazias, f)
          }
        } else {
          //direção random das disponiveis e filtradas
          val (escolhida, novoRand) = randomMove(direcoesValidas, rand)
          print("jogada realizada")
          print(escolhida)
          val (l, c) = escolhida
          val novaPosicao = (linha + l*2, coluna + c*2)
          print(novaPosicao)
          //executa a jogada usando a peça que salta para a casa vazia
          val (tabuleiro, lista) = play(board, player, novaPosicao, (linha, coluna), lstOpenCoords)
          (tabuleiro, rand, lista, Some(novaPosicao))
        }
      }
    }
  }

  def VaiComerRand(Atual: Coord2D, Sentido: Coord2D, pedra: Stone, board: Board): Boolean = {
    val (l1, c1) = Atual
    val (l2, c2) = Sentido

    //obtém a casa intermédia na direção dada
    val novaPosicao = (l1 + l2, c1 + c2)
    val pedracomida = board.get(novaPosicao)

    //há uma peça adversária entre a casa vazia e a peça a mover?
    if (pedracomida != pedra && pedracomida.isEmpty == false && ValidaLimites(novaPosicao)) {
      val (l3, c3) = novaPosicao
      val posicaoPedra = (l3 + l2, c3 + c2)
      val pedraMexer = board.get(posicaoPedra)
      //garantia que a peça atrás é do jogador atual
      if (pedracomida != pedra && ValidaLimites(novaPosicao) && pedraMexer == Some(pedra)) {
        true
      } else {
        false
      }
    } else {
      false
    }

  }

  def ValidaLimites(Atual: Coord2D): Boolean = {
    Atual match {
      //rejeita coordenadas menores que zero, fora do tamanho do tabuleiro e aceita a posição quando está dentro do board.
      case (linha, coluna) if linha < 0 || coluna < 0 => false
      case (linha, coluna) if linha >= size || coluna >= size => false
      case (_, _) => true
    }
  }


  def imprimeLetras(col: Int): Unit = {
    if (col == size) {
      //quebra a linha quando já imprimiu todas as letras
      println()
    } else {
      //escreve a letra da coluna atual e continua
      val letra =  letras(col)
      print(s" $letra  ")
      imprimeLetras(col + 1)
    }
  }
  def letras(col: Int): String = {
    //qual letra usar dentro das 26 letras
    val letraBase = ('A' + (col % 26)).toChar
    //quantas vezes a letra deve ser repetida
    val repeticoes = (col / 26) + 1
    //converte para String e repete a quantidade necessária
    letraBase.toString * repeticoes
  }


}