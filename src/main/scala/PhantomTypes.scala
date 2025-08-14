import cats.effect.{IO, IOApp}

object PhantomTypes extends IOApp.Simple {

  /*
  A Phantom Type is a fancy name that we give to types that are never instantiated by the application. In fact,
   they’re just used by the compiler to statically check properties of the code,
   but they never have any effect in the code at runtime.
   */

  // Let's say we have a Document that can be in one of the following states:
  // - ReadOnly
  // - Writable
  // - Closed
  // We want to ensure that we can only call certain methods on the Document depending on its state.

  // I sealed the traits, but it was possible to define them also as case objects/classes
  // In Scala 3, we could also use opaque type to represent phantom states.
  sealed trait DocumentState

  sealed trait ReadOnly extends DocumentState

  sealed trait Writable extends DocumentState

  sealed trait Closed extends DocumentState

  // Just to try the opaque type with the phantom types
  opaque type ReadAndWrite = ReadOnly | Writable

  case class Document[State <: DocumentState]() {
    // Implicits are resolved at compile time
    // With ev ('evidence'), we can ask the compiler to check the State,
    // it needs to find an evidence that the State is equal to the expected type
    // if the compiler can solve it, it means that the Document (in this case) is in the expected state

    // <:< Subtype evidence, used when you want to define allowed state
    def read(using ev: State <:< ReadAndWrite): Unit = println("Reading the document")

    // =:= Equality evidence, used when you want to define the exact state
    def write(using ev: State =:= Writable): Unit = println("Writing to the document")

    def close(using ev: State <:< (ReadOnly | Writable)): Document[Closed] = Document[Closed]()

    def reopen(using ev: State =:= Closed): Document[Writable] = Document[Writable]()
  }

  private object Document {
    extension [S <: ReadAndWrite](doc: Document[S])
      def readExt(): Unit = println("Reading the document (extension method)")

    extension (doc: Document[Closed])
      def reopenExt: Document[Writable] = Document[Writable]()
  }

  override def run: IO[Unit] =
    val doc = Document[ReadOnly]()

    // doc.close.read // does not compile

    doc.read // works
    // doc.reopen // does not compile, "Cannot prove that PhantomTypes.ReadOnly =:= PhantomTypes.Closed"
    val writableDoc = doc.close.reopen // works, we can chain methods
    writableDoc.write
    writableDoc.close

    import Document.*
    val closedDoc = writableDoc.close
    closedDoc.reopenExt // works, and we used the extension method

    IO.unit
}
