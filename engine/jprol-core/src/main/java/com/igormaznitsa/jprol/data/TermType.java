package com.igormaznitsa.jprol.data;

/**
 * Kind of a Prolog term.
 */
public enum TermType {
  /**
   * An atom, including numbers.
   */
  ATOM,
  /**
   * A structure.
   */
  STRUCT,
  /**
   * A variable.
   */
  VAR,
  /**
   * A single operator token.
   */
  OPERATOR,
  /**
   * A sequence of operator tokens.
   */
  OPERATORS,
  /**
   * A list.
   */
  LIST
}
