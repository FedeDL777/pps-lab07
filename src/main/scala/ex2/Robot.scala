package ex2

import scala.util.Random

type Position = (Int, Int)
enum Direction:
  case North, East, South, West
  def turnRight: Direction = this match
    case Direction.North => Direction.East
    case Direction.East => Direction.South
    case Direction.South => Direction.West
    case Direction.West => Direction.North

  def turnLeft: Direction = this match
    case Direction.North => Direction.West
    case Direction.West => Direction.South
    case Direction.South => Direction.East
    case Direction.East => Direction.North

trait Robot:
  def position: Position
  def direction: Direction
  def turn(dir: Direction): Unit
  def act(): Unit

class SimpleRobot(var position: Position, var direction: Direction) extends Robot:
  def turn(dir: Direction): Unit = direction = dir
  def act(): Unit = position = direction match
    case Direction.North => (position._1, position._2 + 1)
    case Direction.East => (position._1 + 1, position._2)
    case Direction.South => (position._1, position._2 - 1)
    case Direction.West => (position._1 - 1, position._2)

  override def toString: String = s"robot at $position facing $direction"

class DumbRobot(val robot: Robot) extends Robot:
  export robot.{position, direction, act}
  override def turn(dir: Direction): Unit = {}
  override def toString: String = s"${robot.toString} (Dump)"

class LoggingRobot(val robot: Robot) extends Robot:
  export robot.{position, direction, turn}
  override def act(): Unit =
    robot.act()
    println(robot.toString)
class RobotWithBattery(val robot: Robot, var charge: Int) extends Robot:
  export robot.{position, direction, turn}

  def recharge(chargeValue: Int = 10): Unit =
    this.charge = this.charge + chargeValue

  override def act(): Unit = this.charge match
    case n if n > 0 =>
      robot.act()
      this.charge = this.charge - 1
    case _ => println("Charge too low, the robot cant move")
class RobotCanFail(val robot: Robot, val failProbability: Double) extends Robot:
  export robot.{position, direction, turn}

  override def act(): Unit =
    if Random.nextDouble() >= failProbability then
      robot.act()
    else
      println("Robot failed")

class RobotRepeated(val robot: Robot, val repetitions: Int) extends Robot:
  export robot.{direction, turn, position}

  override def act(): Unit =
    for _ <- 1 to repetitions do robot.act()


@main def testRobot(): Unit =
  val robot = LoggingRobot(SimpleRobot((0, 0), Direction.North))
  robot.act() // robot at (0, 1) facing North
  robot.turn(robot.direction.turnRight) // robot at (0, 1) facing East
  robot.act() // robot at (1, 1) facing East
  robot.act() // robot at (2, 1) facing East
