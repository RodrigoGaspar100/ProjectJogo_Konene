package Jogo
import Types.*
import com.sun.source.tree.WhileLoopTree

import scala.collection.parallel.CollectionConverters.*
import scala.collection.parallel.immutable.ParMap

object Main {


  def main(args: Array[String]): Unit = {

    val jogo = new Game()

    val tabuleiroVazio = ParMap.empty[(Int, Int), Stone]



    // Gera o tabuleiro

    val tabuleiroInicializado = jogo.iniciaJogo((0, 0), tabuleiroVazio)



    // Imprime o resultado

    println("Tabuleiro: Inicio")

    jogo.printTabuleiro(tabuleiroInicializado,0,0)


    val list = jogo.lstOpenCoords((0, 0))

    println("lista de Coordenadas de Pontos vazios: " + list)


    val lista = jogo.lstOpenCoords((0, 0))

    val rand = MyRandom(System.currentTimeMillis())

    val (coordEscolhida, novoRand) = jogo.randomMove(lista, rand)


    println("Coordenada aleatória:" + coordEscolhida)

    println("Novo random:" + novoRand)


    val coordenadainicio = (3, 1)

    val coordenadafim = (3, 3)

    val preta = Stone.Black
    val listaVazia = jogo.lstOpenCoords((0, 0)) // Lista atual de buracos
    print("Lista vazia:")
    println(listaVazia)
    // 3. Tentar fazer a jogada

    val (resultado, _) = jogo.play(tabuleiroInicializado, preta, coordenadainicio, coordenadafim, listaVazia)



    // 4. Mostrar o resultado

    resultado match {

      case Some(novoBoard) =>

        println("Tabuleiro: Depois da jogada")
        jogo.Board = novoBoard
        jogo.printTabuleiro(novoBoard,0,0)


      case None =>

        println("A jogada é INVÁLIDA.")

        println("Verifica se a origem tem uma peça preta e o destino está vazio.")
    }
    println("-----------------------------------------------------------------------------------------------")
    println("-----------------------------------------------------------------------------------------------")
    println("-----------------------------------------------------------------------------------------------")
    println("-----------------------------------------------------------------------------------------------")

    val (resBoard, finalRand, novaLista, pecaMovida) = jogo.playRandomly(
      jogo.Board,
      rand,
      Stone.White,
      jogo.lstOpenCoords((0, 0)),
      jogo.randomMove
    )

    // 2. Tratamento do resultado
    resBoard match {
      case Some(tabuleiroAtualizado) =>
        println("Jogada Random")
        // Imprime o tabuleiro que resultou da jogada
        jogo.printTabuleiro(tabuleiroAtualizado,0,0)

      case None =>
        println("Jogada Random: Nenhuma jogada válida")
    }
  }
}