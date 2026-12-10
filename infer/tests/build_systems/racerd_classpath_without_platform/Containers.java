/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.racerdclasspathwithoutplatform;

import java.util.Collection;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentSkipListMap;
import java.util.concurrent.LinkedBlockingQueue;

// The classpath has no platform classes, so the JDK types are placeholders without supertypes. A
// final field that every constructor fills with an allocation of exactly a JDK concurrent
// container must still count as one.
class Containers {
  private final Map<String, String> mConcurrentMap = new ConcurrentHashMap<>();
  private final Map<String, String> mSkipListMap = new ConcurrentSkipListMap<>();
  private final Collection<String> mBlockingQueue = new LinkedBlockingQueue<>();
  private final Map<String, String> mPlainMap = new HashMap<>();

  synchronized void writeAll(String value) {
    mConcurrentMap.put(value, value);
    mSkipListMap.put(value, value);
    mBlockingQueue.add(value);
    mPlainMap.put(value, value);
  }

  String readConcurrentMapOk(String key) {
    return mConcurrentMap.get(key);
  }

  String readSkipListMapOk(String key) {
    return mSkipListMap.get(key);
  }

  boolean readBlockingQueueOk(String value) {
    return mBlockingQueue.contains(value);
  }

  String readPlainMapBad(String key) {
    return mPlainMap.get(key);
  }
}

// the map is built in the constructor that the other one delegates to
class Registry {
  private final Map<Integer, String> mSources = new ConcurrentHashMap<>();
  private final Object mLock = new Object();

  Registry() {
    this(0);
  }

  Registry(int seed) {}

  void add(int id, String source) {
    synchronized (mLock) {
      mSources.put(id, source);
    }
  }

  String sourceOfOk(int id) {
    return mSources.getOrDefault(id, "unknown");
  }
}

// only one constructor stores a concurrent map
class MixedMapConstructors {
  private final Map<String, String> mMap;

  MixedMapConstructors() {
    mMap = new ConcurrentHashMap<>();
  }

  MixedMapConstructors(int unused) {
    mMap = new HashMap<>();
  }

  synchronized void write(String key) {
    mMap.put(key, key);
  }

  String readBad(String key) {
    return mMap.get(key);
  }
}

// the field starts with a concurrent map but is later rebound to a plain one
class ReassignedMap {
  private volatile Map<String, String> mMap = new ConcurrentHashMap<>();

  synchronized void replace() {
    mMap = new HashMap<>();
  }

  synchronized void write(String key) {
    mMap.put(key, key);
  }

  String readBad(String key) {
    return mMap.get(key);
  }
}

// a subclass of the JDK map that overrides the operations with unsafe ones
class UnsafeMap extends ConcurrentHashMap<String, String> implements Map<String, String> {
  private final Map<String, String> mDelegate = new HashMap<>();

  @Override
  public String put(String key, String value) {
    return mDelegate.put(key, value);
  }

  @Override
  public String get(Object key) {
    return mDelegate.get(key);
  }
}

class AllocatedSubclass {
  private final Map<String, String> mMap = new UnsafeMap();

  synchronized void write(String key) {
    mMap.put(key, key);
  }

  String readBad(String key) {
    return mMap.get(key);
  }
}

class InjectedSubclass {
  private final UnsafeMap mMap;

  InjectedSubclass(UnsafeMap map) {
    mMap = map;
  }

  synchronized void write(String key) {
    mMap.put(key, key);
  }

  String readBad(String key) {
    return mMap.get(key);
  }
}

// a static newKeySet that a library subclass declares, here with a plain set behind it
class ExternalFactoryHolder {
  private final Collection<String> mSet = ExternalFactory.newKeySet("unsafe overload");

  synchronized void write(String value) {
    mSet.add(value);
  }

  boolean readBad(String value) {
    return mSet.contains(value);
  }
}

// a library's static newKeySet(int), with the JDK's signature, returning a plain set
class LibraryKeySetHolder {
  private final Collection<String> mSet = LibrarySets.newKeySet(8);

  synchronized void write(String value) {
    mSet.add(value);
  }

  boolean readBad(String value) {
    return mSet.contains(value);
  }
}

// deserialization restores the field without running the constructor, so it may hold any map
class SerializedMap implements java.io.Serializable {
  private static final long serialVersionUID = 1L;
  private final Map<String, String> mMap = new ConcurrentHashMap<>();

  synchronized void write(String key) {
    mMap.put(key, key);
  }

  String readBad(String key) {
    return mMap.get(key);
  }
}

class SerializedKeySet implements java.io.Serializable {
  private static final long serialVersionUID = 1L;
  private final Collection<String> mSet = ConcurrentHashMap.newKeySet(8);

  synchronized void write(String value) {
    mSet.add(value);
  }

  boolean readBad(String value) {
    return mSet.contains(value);
  }
}

// the capture knows nothing about the platform superclass, which may make the class serializable
class PlatformSubclassMap extends java.util.Random {
  private final Map<String, String> mMap = new ConcurrentHashMap<>();

  synchronized void write(String key) {
    mMap.put(key, key);
  }

  String readBad(String key) {
    return mMap.get(key);
  }
}

// the class replaces its final field through reflection
class ReflectivelyReplacedMap {
  private final Map<String, String> mMap = new ConcurrentHashMap<>();

  void replace() throws ReflectiveOperationException {
    java.lang.reflect.Field field = ReflectivelyReplacedMap.class.getDeclaredField("mMap");
    field.setAccessible(true);
    field.set(this, new HashMap<String, String>());
  }

  synchronized void write(String key) {
    mMap.put(key, key);
  }

  String readBad(String key) {
    return mMap.get(key);
  }
}
