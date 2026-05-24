import cats.data.EitherT
import cats.syntax.all._
import java.time.{LocalDateTime, Duration}
import scala.concurrent.{Future, ExecutionContext}

case class Task(
                 id: Int,
                 title: String,
                 description: String,
                 deadline: LocalDateTime,
                 completed: Boolean
               )

case class TaskView(
                     id: Int,
                     title: String,
                     description: String,
                     deadline: String,
                     deadlineStatus: DeadlineStatus,
                     completed: Boolean
                   )

case class TaskState(
                      tasks: List[Task],
                      nextId: Int
                    )

class TaskService(implicit ec: ExecutionContext) {
  private var state: TaskState = TaskState(List.empty, 1)

  def getAllTasks: Future[List[TaskView]] = Future {
    val now = LocalDateTime.now()

    // Приоритеты для групп
    val priorityMap = Map(
      "overdue"  -> 0,
      "critical" -> 1,
      "warning"  -> 2,
      "today"    -> 3,
      "normal"   -> 4
    )

    state.tasks
      .map(task => taskToView(task, now))
      .sortBy { taskView =>
        if (taskView.completed) {
          // Выполненные в самый конец - используем простые значения
          (1, 999, Long.MaxValue, taskView.id)
        } else {
          val priority = priorityMap.getOrElse(taskView.deadlineStatus.urgencyClass, 5)
          // Для просроченных: чем больше просрочка, тем выше 
          // Для активных: чем меньше осталось, тем выше
          val timeOrder = if (taskView.deadlineStatus.secondsLeft < 0) {
            // Для просроченных используем отрицательное значение,
            // чтобы более давние были выше
            taskView.deadlineStatus.secondsLeft
          } else {
            // Для активных - прямое значение
            taskView.deadlineStatus.secondsLeft
          }
          (0, priority, timeOrder, taskView.id)
        }
      }
  }

  private def taskToView(task: Task, now: LocalDateTime): TaskView = {
    val status = TimeUtils.getDeadlineStatus(task.deadline, now)

    TaskView(
      task.id,
      task.title,
      task.description,
      TimeUtils.formatDateTime(task.deadline),
      status,
      task.completed
    )
  }

  def addTask(title: String, description: String, deadlineStr: String):
  EitherT[Future, String, TaskView] = {

    EitherT.fromOption[Future](
      TimeUtils.parseDateTime(deadlineStr),
      "Неверный формат даты. Используйте yyyy-MM-dd HH:mm"
    ).map { deadline =>
      val newTask = Task(state.nextId, title, description, deadline, false)
      state = state.copy(
        tasks = state.tasks :+ newTask,
        nextId = state.nextId + 1
      )
      taskToView(newTask, LocalDateTime.now())
    }
  }

  def toggleTask(id: Int): Future[Option[TaskView]] = Future {
    state.tasks
      .find(_.id == id)
      .map { task =>
        val updated = task.copy(completed = !task.completed)
        state = state.copy(
          tasks = state.tasks.map(t => if (t.id == id) updated else t)
        )
        taskToView(updated, LocalDateTime.now())
      }
  }

  def deleteTask(id: Int): Future[Boolean] = Future {
    val exists = state.tasks.exists(_.id == id)
    state = state.copy(
      tasks = state.tasks.filterNot(_.id == id)
    )
    exists
  }
}