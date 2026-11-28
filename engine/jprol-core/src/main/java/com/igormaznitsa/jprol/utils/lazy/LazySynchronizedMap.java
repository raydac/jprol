package com.igormaznitsa.jprol.utils.lazy;

import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.locks.ReentrantLock;
import java.util.function.BiConsumer;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/**
 * The container allows to organize a lazy map collection where the main map object will not be allocated if there is not write operations.
 * It is thread safe and appropriate to wrap a concurrent maps.
 *
 * @param <K> key type
 * @param <V> value type
 * @since 3.0.0
 */
public class LazySynchronizedMap<K, V> implements Map<K, V> {
  private final Supplier<Map<K, V>> supplier;
  private final ReentrantLock locker = new ReentrantLock();
  private volatile Map<K, V> map;

  /**
   * Creates a new LazySynchronizedMap.
   */
  public LazySynchronizedMap() {
    this(HashMap::new);
  }

  /**
   * Creates a new LazySynchronizedMap.
   *
   * @param supplier factory used the first time the value is needed
   */
  public LazySynchronizedMap(final Supplier<Map<K, V>> supplier) {
    this.supplier = supplier;
  }

  @Override
  public void forEach(final BiConsumer<? super K, ? super V> action) {
    if (this.map == null) {
      return;
    }
    this.locker.lock();
    try {
      if (this.map != null) {
        this.map.forEach(action);
      }
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public void replaceAll(final BiFunction<? super K, ? super V, ? extends V> function) {
    if (this.map == null) {
      return;
    }
    this.locker.lock();
    try {
      if (this.map != null) {
        this.map.replaceAll(function);
      }
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V getOrDefault(final Object key, final V defaultValue) {
    if (this.map == null) {
      return defaultValue;
    }
    this.locker.lock();
    try {
      return this.map == null ? defaultValue : this.map.getOrDefault(key, defaultValue);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V putIfAbsent(final K key, final V value) {
    this.locker.lock();
    try {
      if (this.map == null) {
        this.map = this.supplier.get();
      }
      return this.map.putIfAbsent(key, value);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public boolean remove(final Object key, final Object value) {
    if (this.map == null) {
      return false;
    }
    this.locker.lock();
    try {
      return this.map != null && this.map.remove(key, value);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public boolean replace(final K key, final V oldValue, final V newValue) {
    return Map.super.replace(key, oldValue, newValue);
  }

  @Override
  public V replace(final K key, final V value) {
    if (this.map == null) {
      return null;
    }
    this.locker.lock();
    try {
      return this.map == null ? null : this.map.replace(key, value);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V computeIfAbsent(final K key, final Function<? super K, ? extends V> mappingFunction) {
    this.locker.lock();
    try {
      if (this.map == null) {
        this.map = this.supplier.get();
      }
      return this.map.computeIfAbsent(key, mappingFunction);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V computeIfPresent(final K key,
                            final BiFunction<? super K, ? super V, ? extends V> remappingFunction) {
    if (this.map == null) {
      return null;
    }
    this.locker.lock();
    try {
      return this.map == null ? null : this.map.computeIfPresent(key, remappingFunction);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V compute(final K key,
                   final BiFunction<? super K, ? super V, ? extends V> remappingFunction) {
    this.locker.lock();
    try {
      if (this.map == null) {
        this.map = this.supplier.get();
      }
      return this.map.compute(key, remappingFunction);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V merge(final K key, final V value,
                 final BiFunction<? super V, ? super V, ? extends V> remappingFunction) {
    this.locker.lock();
    try {
      if (this.map == null) {
        this.map = this.supplier.get();
      }
      return this.map.merge(key, value, remappingFunction);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public int size() {
    if (this.map == null) {
      return 0;
    }
    this.locker.lock();
    try {
      return this.map == null ? 0 : this.map.size();
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public boolean isEmpty() {
    if (this.map == null) {
      return true;
    }
    this.locker.lock();
    try {
      return this.map == null || this.map.isEmpty();
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public boolean containsKey(final Object key) {
    if (this.map == null) {
      return false;
    }
    this.locker.lock();
    try {
      return this.map != null && this.map.containsKey(key);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public boolean containsValue(final Object value) {
    if (this.map == null) {
      return false;
    }
    this.locker.lock();
    try {
      return this.map != null && this.map.containsValue(value);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V get(final Object key) {
    if (this.map == null) {
      return null;
    }
    this.locker.lock();
    try {
      return this.map == null ? null : this.map.get(key);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V put(final K key, final V value) {
    this.locker.lock();
    try {
      if (this.map == null) {
        this.map = this.supplier.get();
      }
      return this.map.put(key, value);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public V remove(final Object key) {
    if (this.map == null) {
      return null;
    }
    this.locker.lock();
    try {
      return this.map == null ? null : this.map.remove(key);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public void putAll(final Map<? extends K, ? extends V> source) {
    if (source.isEmpty()) {
      return;
    }
    this.locker.lock();
    try {
      if (this.map == null) {
        this.map = this.supplier.get();
      }
      this.map.putAll(source);
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public void clear() {
    if (this.map == null) {
      return;
    }
    this.locker.lock();
    try {
      if (this.map != null) {
        this.map.clear();
        this.map = null;
      }
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public Set<K> keySet() {
    if (this.map == null) {
      return Set.of();
    }
    this.locker.lock();
    try {
      return this.map == null ? Set.of() : new HashSet<>(this.map.keySet());
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public Collection<V> values() {
    if (this.map == null) {
      return List.of();
    }
    this.locker.lock();
    try {
      return this.map == null ? List.of() : new ArrayList<>(this.map.values());
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public Set<Map.Entry<K, V>> entrySet() {
    if (this.map == null) {
      return Set.of();
    }
    this.locker.lock();
    try {
      if (this.map == null) {
        return Set.of();
      }
      return this.map.entrySet().stream()
          .map(entry -> Map.entry(entry.getKey(), entry.getValue()))
          .collect(Collectors.toCollection(HashSet::new));
    } finally {
      this.locker.unlock();
    }
  }

  /**
   * Whether this object is instantiated.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isInstantiated() {
    return this.map != null;
  }

  /**
   * Get the map of this object.
   *
   * @param forceSupply when true, creates the value when it does not exist yet
   * @return the map of this object
   */
  public Map<K, V> getMap(final boolean forceSupply) {
    if (!forceSupply && this.map == null) {
      return Map.of();
    }
    this.locker.lock();
    try {
      if (this.map == null && forceSupply) {
        this.map = this.supplier.get();
      }
      return this.map == null ? Map.of() : this.map;
    } finally {
      this.locker.unlock();
    }
  }

  @Override
  public String toString() {
    if (this.map == null) {
      return Map.of().toString();
    }
    this.locker.lock();
    try {
      return this.map == null ? Map.of().toString() : this.map.toString();
    } finally {
      this.locker.unlock();
    }
  }

}
