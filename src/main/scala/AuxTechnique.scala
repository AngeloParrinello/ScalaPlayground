object AuxTechnique extends App {

  // Let's first define the TypeClass (aka the trait with the stuff that we want to implement for a specific type)
  trait ElementOf[C] {
    type ElementType

    def first(c: C): Option[ElementType]
  }

  private object ElementOf:
    // Here is the trick: useful when you have an associated type inside a typeclass and
    // you want to pull it out so the compiler can infer it for you
    // Aux is just a way to extract the result of a type level computation
    private type Aux[C, E] = ElementOf[C] {type ElementType = E}

    // Let's define some instances of the ElementOf typeclass

    // Fist option, we can define a specific instance for List[Int]
    given elementOfList: ElementOf[List[Int]] with
      type ElementType = Int
      def first(e: List[Int]): Option[Int] = e.headOption

    // Otherwise, we can use a generic instance for any Option of type A
    given elementOfOption[A]: ElementOf[Option[A]] with
      type ElementType = A
      def first(e: Option[A]): Option[A] = e

    // Third option, if we do not want to specific the type of the elements (see line 41 where we create an instance of Vector),
    // we need to define the implicit with A and then another type parameter C that is a subtype of Vector[A]
    given vectorElementOf[A, C <: Vector[A]]: ElementOf[C] with
      type ElementType = A
      def first(e: C): Option[A] = e.headOption

    def printFirst[C, E](c: C)(using elem: ElementOf.Aux[C, E]): Unit = elem.first(c).foreach(elem => println(s"First element: $elem"))

    def summonFirst[C, E](c: C)(using elem: ElementOf.Aux[C, E]): Option[E] = elem.first(c)


  // Let's try it out
  import ElementOf.*

  private val option: Option[String] = Some("Hello")
  private val vector = Vector("Scala", "Rocks")
  private val list = List(1, 2, 3)
  // private val wrongList: List[String] = List("A", "B", "C")

  printFirst(list)
  printFirst(option)
  printFirst(vector)
  // printFirst(wrongList) // does not compile, because the ElementOf instance for List[Int] does not match List[String]

  val firstOption: Option[String] = summonFirst(option)
  val firstVector: Option[String] = summonFirst(vector)
  val firstList: Option[Int] = summonFirst(list)
}
