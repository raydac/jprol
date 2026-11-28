package com.igormaznitsa.jprol.trace;

/**
 * Port reported for a traced goal.
 */
public enum TraceEvent {
  /**
   * The goal is entered.
   */
  CALL,
  /**
   * The goal is tried again.
   */
  REDO,
  /**
   * The goal fails, with no paired exit.
   */
  FAIL,
  /**
   * The goal succeeds.
   */
  EXIT
}
