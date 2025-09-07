package recfun

object RecFun extends RecFunInterface:

  def main(args: Array[String]): Unit =
    println("Pascal's Triangle")
    for row <- 0 to 10 do
      for col <- 0 to row do
        print(s"${pascal(col, row)} ")
      println()

  /**
   * Exercise 1
   */
  def pascal(c: Int, r: Int): Int = {
    if(c == r || c == 0) {
      return 1
    }
    else {
      return pascal(c, r-1) + pascal(c-1, r-1)
    }
  }

  /**
   * Exercise 2
   */
  def balance(chars: List[Char]): Boolean = {
    
    def find(num_find: Int, chars: List[Char]): (Int, List[Char]) = {
      if(chars == Nil) (num_find,Nil)
      else if(chars.head == '(') find(num_find +1, chars.tail)
      else if(chars.head == ')') {
        if(num_find > 0) find(num_find - 1, chars.tail)
        else (-1, Nil)
      }
      else find(num_find, chars.tail)
    }
    val (num_find, _) = find(0, chars)
    num_find == 0
  }

  /**
   * Exercise 3
   */
  def countChange(money: Int, coins: List[Int]): Int = {
    var result: Int = 0
    var coins_list: List[Int] = coins.sorted
    if(money < 0 || coins.isEmpty){
      result = 0
    }
    else if(money == 0) {
      result = 1;
    }
    else {
      result = countChange(money - coins.head, coins) + countChange(money, coins.tail)
    }
    return result
  }

