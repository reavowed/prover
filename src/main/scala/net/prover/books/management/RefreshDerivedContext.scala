package net.prover.books.management

import net.prover.books.keys.ListWithKeys
import net.prover.books.model.Book
import net.prover.entries.GlobalContext
import net.prover.model.entries.ChapterEntry

/**
  * Recalculates what each entry stores about the entries before it (see [[ChapterEntry.refreshDerivedContext]]), so
  * that, for example, adding, moving or deleting a qualifier immediately updates the qualified inferences of the
  * properties after it. Entries are only replaced if their stored context has changed, and the books are returned
  * unchanged if no entry was.
  */
object RefreshDerivedContext {
  def apply(books: ListWithKeys[Book]): ListWithKeys[Book] = {
    val context = GlobalContext(books)
    var anyRefreshed = false
    val refreshedBooks = context.booksWithContexts.map { bookWithContext =>
      bookWithContext.book.setChapters(bookWithContext.chaptersWithContexts.map { chapterWithContext =>
        chapterWithContext.chapter.setEntries(chapterWithContext.entriesWithContexts.map { entryWithContext =>
          // The stored context only depends on what the earlier entries say, not on their own stored context, so it
          // doesn't matter that the earlier entries here are the unrefreshed ones
          val refreshedEntry = entryWithContext.entry.refreshDerivedContext(entryWithContext.availableEntries)
          if (!(refreshedEntry eq entryWithContext.entry)) anyRefreshed = true
          refreshedEntry
        }.toList)
      }.toList)
    }
    if (anyRefreshed) ListWithKeys(refreshedBooks) else books
  }
}
