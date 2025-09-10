


case class Todo(id: Int, text: String, done: Boolean = false)

type TodoList = List[Todo]

def showTodos(todos: TodoList): Unit = 
  if todos.isEmpty then
    println("No tasks yet")
  else
    todos.foreach { t => 
      val status = if t.done then "[x]" else "[ ]"
      println(s"${t.id}. $status ${t.text}")
    }



def completeTask(todos: TodoList, id: Int): TodoList =
  todos.map { t => 
    if t.id == id then t.copy(done = true) else t }

def addTask(todos: TodoList, newTask: String): TodoList =
  todos :+ Todo(todos.length, newTask, false)




def printHelp(): Unit =
  println("welcome to the help menu!\ntype 'add <task to add>' in order to add a task to your tasklist!\ntype 'finish <task to complete>' to finiish a task\ntype 'quit' to exit the program\ntype 'help' to show this menu!")

@main def main(): Unit =
  printHelp()
  
  def loop(todos: TodoList): Unit =
    showTodos(todos)
    val input = scala.io.StdIn.readLine()
    input match
    case cmd if cmd.startsWith("add ") =>
      val newTodos = addTask(todos, cmd.stripPrefix("add ").trim)
      loop(newTodos)

    case cmd if cmd.startsWith("finish ") =>
      cmd match
      case idGuy if idGuy.stripPrefix("finish ").toIntOption.isDefined =>
        val id = cmd.stripPrefix("finish ").trim.toInt
        val newTodos = completeTask(todos, id)
        loop(newTodos)
      case idGuy if !(idGuy.stripPrefix("finish ").toIntOption.isDefined)=>
        println("this is not a valid option! should be a number!")
        loop(todos)

    case "help" =>
      printHelp()
      loop(todos)

    case "quit" =>
      println("Goodbye!")

    case _ =>
      println(s"$input is not a recognized command")
      loop(todos)

  loop(Nil)
