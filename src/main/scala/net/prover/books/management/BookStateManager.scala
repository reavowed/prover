package net.prover.books.management

import net.prover.books.keys.ListWithKeys
import net.prover.books.model.Book
import net.prover.books.writing.WriteBooks
import net.prover.entries.GlobalContext
import net.prover.model.entries.{ChapterEntry, Theorem}
import org.slf4j.{Logger, LoggerFactory}
import org.springframework.stereotype.Service

import scala.concurrent.ExecutionContext

@Service
class BookStateManager {
  private var _globalContext: GlobalContext = GlobalContext(ListWithKeys.empty)

  def globalContext: GlobalContext = _globalContext
  def books: Seq[Book] = _globalContext.allBooks

  /**
    * Performs an update to the books, which sets the new books via the function it's given, and then saves any changed
    * files. Unless the update only changes theorems, the new books first have their derived context refreshed (see
    * [[RefreshDerivedContext]]), and are then checked by [[CheckCitedGeneratedInferences]], which throws a
    * `BadRequestException` to reject the update - in which case the books are left as they were. Reloading from disk
    * (`isReload`) skips both, as freshly parsed books are already consistent.
    */
  def updateBooks[T](performUpdate: (ListWithKeys[Book] => GlobalContext) => T, isReload: Boolean = false): T = {
    this.synchronized {
      var wasUpdated = false
      val oldContext = _globalContext
      val result = try {
        performUpdate(newBooks => {
          _globalContext = if (isReload || BookStateManager.onlyTheoremsChanged(oldContext.booksWithKeys, newBooks)) {
            GlobalContext(newBooks)
          } else {
            val newContext = GlobalContext(RefreshDerivedContext(newBooks))
            CheckCitedGeneratedInferences(oldContext, newContext).get
            newContext
          }
          wasUpdated = true
          _globalContext
        })
      } catch {
        case e: Throwable =>
          _globalContext = oldContext
          throw e
      }
      if (wasUpdated) {
        val newContext = _globalContext
        WriteBooks(oldContext.booksWithContexts, newContext.booksWithContexts)
      }
      result
    }
  }

  ExecutionContext.global.execute(() => {
    ReloadBooks()(this)
  })

}

object BookStateManager {
  val logger: Logger = LoggerFactory.getLogger(BookStateManager.getClass)

  /**
    * Whether an update only changed the proofs of theorems, which can't affect the inferences that entries generate from
    * the entries before them - so refreshing their derived context and checking citations can be skipped, to keep proof
    * editing fast. Theorems are compared by statement (as their statements can be used when generating inferences, e.g.
    * to drop a premise of a qualified construction), and other entries by identity, as an unchanged entry keeps the
    * same object.
    */
  def onlyTheoremsChanged(oldBooks: ListWithKeys[Book], newBooks: ListWithKeys[Book]): Boolean = {
    def sameEntry(first: ChapterEntry, second: ChapterEntry): Boolean = (first, second) match {
      case (firstTheorem: Theorem, secondTheorem: Theorem) => firstTheorem.id == secondTheorem.id
      case _ => first eq second
    }
    def sameObjects(first: Seq[ChapterEntry], second: Seq[ChapterEntry]): Boolean = {
      first.length == second.length && first.zip(second).forall { case (a, b) => sameEntry(a, b) }
    }
    val oldBookList = oldBooks.list
    val newBookList = newBooks.list
    oldBookList.length == newBookList.length && oldBookList.zip(newBookList).forall { case (oldBook, newBook) =>
      val oldChapters = oldBook.chaptersWithKeys.list
      val newChapters = newBook.chaptersWithKeys.list
      oldBook.title == newBook.title &&
        oldBook.imports == newBook.imports &&
        oldChapters.length == newChapters.length &&
        oldChapters.zip(newChapters).forall { case (oldChapter, newChapter) =>
          sameObjects(oldChapter.entriesWithKeys.list, newChapter.entriesWithKeys.list)
        }
    }
  }
}
