object MatchTypes extends App {
  // Match type: extract element type from certain container types
  type ElementTypeOf[C] = C match
    case List[t] => t
    case Option[t] => t
    case Map[k, v] => (k, v)
    case String => Char
    case BigInt => Int

  // Method: works only if C is one of the specified types
  // Note that if I try to comment out one of the cases, the compiler will complain
  def headAsElementType[C](c: C): ElementTypeOf[C] =
    c match {
      case list: List[_] => list.head
      case option: Option[_] => option.get
      case map: Map[_, _] => map.head
      case str: String => str.head
      case bigInt: BigInt => bigInt.intValue()
    }

  // I cannot define a method in this way, because the compiler cannot infer the type of C
  //  def headOptionAsElementType[C](c: C): Option[ElementTypeOf[C]] =
  //    c match {
  //      case list: List[_] => list.headOption
  //      // Here it returns an Option[?] and the compiler must check that Option[_] is a subtype of Option[ElementTypeOf[C]]
  //      // but it cannot treat Option[?] as Option[ElementTypeOf[C]] without an explicit cast
  //      // i.e. we should do option.asInstanceOf[Option[ElementTypeOf[C]]]
  //      // So in these cases the compiler is checking two types inside a generic, and it is stricter.
  //      // And we lost the compile time safety.
  //      case option: Option[_] => option
  //      case map: Map[_, _] => map.headOption
  //      case str: String => str.headOption
  //      case bigInt: BigInt => Some(bigInt.intValue())
  //    }

  // Alternative way: use a typeclass to extract the head element from the container
  private object HeadOption {
    // Typeclass: knows how to get head element from container C
    trait HeadOption[C]:
      def headOption(c: C): Option[ElementTypeOf[C]]

    given [A]: HeadOption[List[A]] with
      def headOption(c: List[A]): Option[ElementTypeOf[List[A]]] = c.headOption

    given [A]: HeadOption[Option[A]] with
      def headOption(c: Option[A]): Option[ElementTypeOf[Option[A]]] = c

    given [K, V]: HeadOption[Map[K, V]] with
      def headOption(c: Map[K, V]): Option[ElementTypeOf[Map[K, V]]] = c.headOption

    given HeadOption[String] with
      def headOption(c: String): Option[ElementTypeOf[String]] = c.headOption

    given HeadOption[BigInt] with
      def headOption(c: BigInt): Option[ElementTypeOf[BigInt]] = Some(c.intValue())

    // This does not work, so we are still linked to the ElementTypeOf[C] match type
    // given HeadOption[Long] with
    //  def headOption(c: Long): Option[ElementTypeOf[Long]] = Some(c.toInt)
  }

  import HeadOption.*

  // Same method as above, but using the typeclass and the match type
  private def headOptionAsElementType[C](c: C)(using headOption: HeadOption[C]): Option[ElementTypeOf[C]] =
    headOption.headOption(c)

  // Examples
  val list = List(1, 2, 3)
  val option = Option("Hello")
  private val map = Map("one" -> 1, "two" -> 2)
  private val string = "Scala"
  private val bigInt = BigInt(123456789)

  private val maybeHeadList: Option[Int] = headOptionAsElementType(list)
  private val maybeHeadOptionStr: Option[String] = headOptionAsElementType(option)
  private val maybeHeadMap: Option[(String, Int)] = headOptionAsElementType(map)
  private val maybeHeadString: Option[Char] = headOptionAsElementType(string)
  private val maybeHeadBigInt: Option[Int] = headOptionAsElementType(bigInt)

  private val headList: Int = headAsElementType(list)
  private val headOptionStr: String = headAsElementType(option)
  private val headMap: (String, Int) = headAsElementType(map)
  private val headString: Char = headAsElementType(string)
  private val headBigInt: Int = headAsElementType(bigInt)

  println(s"Head of list: $maybeHeadList")
  println(s"Head of option: $maybeHeadOptionStr")
  println(s"Head of map: $maybeHeadMap")
  println(s"Head of string: $maybeHeadString")

  println(s"Head of bigInt: $maybeHeadBigInt")
  println(s"Head of list: $headList")
  println(s"Head of option: $headOptionStr")
  println(s"Head of map: $headMap")
  println(s"Head of string: $headString")
}
