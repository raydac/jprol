package com.igormaznitsa.jprol.logic;

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.exceptions.RuntimeIOException;
import com.igormaznitsa.prologparser.GenericPrologParser;
import com.igormaznitsa.prologparser.PrologParser;
import com.igormaznitsa.prologparser.terms.PrologTerm;
import java.io.IOException;
import java.io.Reader;

/**
 * Reads Prolog text and builds a term for each clause or directive.
 */
public class JProlTreeBuilder implements AutoCloseable {

  private final JProlContext context;
  private final PrologParser parser;

  /**
   * Creates a new JProlTreeBuilder.
   *
   * @param context     engine context for the call
   * @param reader      Prolog source
   * @param closeReader the close reader
   */
  public JProlTreeBuilder(
      final JProlContext context,
      final Reader reader,
      final boolean closeReader
  ) {
    this.context = context;
    this.parser = new GenericPrologParser(reader, this.context.makeParserContext()) {
      @Override
      protected boolean isCloseReader() {
        return closeReader;
      }
    };
  }

  /**
   * Next clause or directive, or {@code null} at the end of the input.
   *
   * @return the result
   */
  public Term readPhraseAndMakeTree() {
    if (this.parser.hasNext()) {
      final PrologTerm result = this.parser.next();
      return Terms.fromParsed(this.context, result);
    } else {
      return null;
    }
  }

  @Override
  public void close() {
    try {
      this.parser.close();
    } catch (IOException ex) {
      throw new RuntimeIOException(ex);
    }
  }
}
