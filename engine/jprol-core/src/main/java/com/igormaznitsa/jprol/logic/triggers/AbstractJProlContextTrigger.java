/*
 * Copyright 2014 Igor Maznitsa (http://www.igormaznitsa.com).
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package com.igormaznitsa.jprol.logic.triggers;

import static com.igormaznitsa.jprol.utils.ProlUtils.normalizeSignature;
import static com.igormaznitsa.jprol.utils.ProlUtils.reassembleSignatureOrNull;
import static java.util.Collections.unmodifiableMap;

import java.util.Collections;
import java.util.EnumSet;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Trigger that records which predicate indicators it watches.
 */
public abstract class AbstractJProlContextTrigger implements JProlContextTrigger {

  private final Map<String, Set<JProlTriggerType>> signatureMap;
  private final Map<String, Set<JProlTriggerType>> immutableMap;

  /**
   * Creates a trigger with an empty set of watched predicate indicators.
   */
  public AbstractJProlContextTrigger() {
    this.signatureMap = new ConcurrentHashMap<>();
    this.immutableMap = unmodifiableMap(this.signatureMap);
  }

  /**
   * Watches a predicate indicator for the given trigger events.
   *
   * @param signature    predicate indicator in {@code name/arity} form
   * @param triggerTypes events to watch for the signature
   */
  public void register(final String signature,
                       final Set<JProlTriggerType> triggerTypes) {
    String validatedSignature = reassembleSignatureOrNull(signature);

    if (validatedSignature == null) {
      throw new IllegalArgumentException("Wrong signature format [" + signature + ']');
    } else {
      validatedSignature = normalizeSignature(validatedSignature);
    }
    this.signatureMap.put(validatedSignature,
        Collections.unmodifiableSet(EnumSet.copyOf(triggerTypes)));
  }

  /**
   * Forgets every predicate indicator this trigger watches.
   */
  public void clear() {
    this.signatureMap.clear();
  }

  /**
   * Stops watching one predicate indicator.
   *
   * @param signature predicate indicator in {@code name/arity} form
   */
  public void remove(final String signature) {
    String validatedSignature = reassembleSignatureOrNull(signature);

    if (validatedSignature == null) {
      throw new IllegalArgumentException("Wrong signature format [" + signature + ']');
    } else {
      validatedSignature = normalizeSignature(validatedSignature);
    }
    this.signatureMap.remove(validatedSignature);
  }

  @Override
  public Map<String, Set<JProlTriggerType>> getSignatures() {
    return this.immutableMap;
  }
}
