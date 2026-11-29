package net.prover.controllers

import net.prover.MockitoHelpers
import net.prover.books.keys.ListWithKeys
import net.prover.books.management.{BookStateManager, CheckCitedGeneratedInferences, CheckTermJustifications, CheckUniquenessInferencesNotDuplicated, QualifiedBookFixtures, RefreshDerivedContext}
import net.prover.books.model.Book
import net.prover.entries.{EntryWithContext, GlobalContext}
import net.prover.model.entries.ChapterEntry
import org.mockito.Mockito
import org.mockito.invocation.InvocationOnMock

/** Books that are only held in memory, with a real book service where only the reading and writing of files is mocked. */
trait InMemoryBooks extends QualifiedBookFixtures with MockitoHelpers {
  class Books(entries: Seq[ChapterEntry]) {
    private var _globalContext: GlobalContext = context(entries)
    def globalContext: GlobalContext = _globalContext

    private val bookStateManager = mock[BookStateManager]
    Mockito.when(bookStateManager.globalContext).thenAnswer((_: InvocationOnMock) => _globalContext)
    Mockito.when(bookStateManager.updateBooks[Any](any, org.mockito.ArgumentMatchers.anyBoolean())).thenAnswer { (invocation: InvocationOnMock) =>
      invocation.getArgument[(ListWithKeys[Book] => GlobalContext) => Any](0) { newBooks =>
        val newContext = if (BookStateManager.onlyTheoremsChanged(_globalContext.booksWithKeys, newBooks)) {
          GlobalContext(newBooks)
        } else {
          val refreshedContext = GlobalContext(RefreshDerivedContext(newBooks))
          CheckCitedGeneratedInferences(_globalContext, refreshedContext).get
          CheckTermJustifications(refreshedContext).get
          CheckUniquenessInferencesNotDuplicated(refreshedContext).get
          refreshedContext
        }
        _globalContext = newContext
        newContext
      }
    }
    val bookService = new BookService(using bookStateManager)

    val bookKey: String = _globalContext.booksWithContexts.head.bookKey
    val chapterKey: String = _globalContext.booksWithContexts.head.chaptersWithContexts.head.chapterKey
    def getEntry(name: String): EntryWithContext = _globalContext.allEntries.find(_.entry.name == name).get
    def getEntryKey(name: String): String = getEntry(name).entryKey
  }
}
