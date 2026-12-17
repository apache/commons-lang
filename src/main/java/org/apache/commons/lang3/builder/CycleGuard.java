/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *      https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.commons.lang3.builder;

import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.Map;

/**
 * Detects cycles in a recursive builder operation by tracking, per thread, the objects or pairs of objects on the current path.
 *
 * <p>
 * A builder calls {@code enter} before it recurses into an object or pair, and {@code exit} in a {@code finally} block afterwards. {@code enter} returns
 * {@link #CYCLE} if the object or pair is already on the path, so the cycle is cut at its first repetition. Objects are compared by identity, and a pair also
 * matches its swapped pair.
 * </p>
 *
 * <p>
 * Each successful {@code enter} must be matched by exactly one {@code exit}, in reverse entry order, using the same guard, path array, and thread. Do not
 * call {@code exit} for an entry that returned {@link #CYCLE}.
 * </p>
 *
 * <p>
 * The first {@value #LEVELS} levels are kept in a per-thread array, allocated on first access. Reference comparisons avoid identity hash codes, map updates,
 * and further guard allocation for shallow paths. The first deeper entry creates a map and copies the array entries into it; subsequent deep entries check
 * only the map. Map creation and resizing allocate storage, and pair keys are created when accessing the pair map. When the path unwinds, copied entries
 * are removed one at a time, and the map is dropped at the outermost exit.
 * An initialized path then retains only an array of {@code null}s, a JDK type, so it does not pin this class loader or retain the traversed objects.
 * </p>
 *
 * <p>
 * Use {@link ForObjects}, from {@link #ofObjects()}, to track single objects, and {@link ForPairs}, from {@link #ofPairs()}, to track pairs. Objects must not
 * be {@code null}.
 * </p>
 *
 * <pre>{@code
 * final Object[] path = GUARD.path();
 * final int level = GUARD.enter(path, object);
 * if (level == CycleGuard.CYCLE) {
 *     // handle the cycle
 * } else {
 *     try {
 *         // recurse into object
 *     } finally {
 *         GUARD.exit(path, level, object);
 *     }
 * }
 * }</pre>
 */
abstract class CycleGuard {

    /**
     * Tracks single objects.
     */
    static final class ForObjects extends CycleGuard {

        /**
         * Constructs a guard for single objects.
         */
        private ForObjects() {
            super(1);
        }

        /**
         * Tests whether an object is on the current path of this thread.
         *
         * @param object the object.
         * @return whether the object is on the current path.
         */
        boolean contains(final Object object) {
            final Object[] path = path();
            if (path[0] == null) {
                return false;
            }
            final Object copied = path[copiedIndex];
            if (copied != null && (Integer) copied == LEVELS) {
                return map(path).containsKey(object);
            }
            for (int level = 0; level < LEVELS; level++) {
                final Object entry = path[level];
                if (entry == null) {
                    return false;
                }
                if (entry == object) {
                    return true;
                }
            }
            // A partially copied map contains only entries already checked in the array.
            return false;
        }

        /**
         * Enters an object.
         *
         * @param path   the path array of this thread, from {@link #path()}.
         * @param object the non-null object.
         * @return the level to pass to {@link #exit(Object[], int, Object)}, or {@link #CYCLE} if the object is already on the path, in which case
         *         {@link #exit(Object[], int, Object)} must not be called.
         */
        int enter(final Object[] path, final Object object) {
            if (path[LEVELS - 1] != null) {
                return enterDeep(path, object);
            }
            int level = 0;
            for (Object entry; (entry = path[level]) != null; level++) {
                if (entry == object) {
                    return CYCLE;
                }
            }
            path[level] = object;
            return level;
        }

        /**
         * Exits an object entered at the given level.
         *
         * @param path   the path array passed to {@link #enter(Object[], Object)}.
         * @param level  the level returned by {@link #enter(Object[], Object)}.
         * @param object the object passed to {@link #enter(Object[], Object)}.
         */
        void exit(final Object[] path, final int level, final Object object) {
            if (level == DEEP) {
                map(path).remove(object);
                return;
            }
            path[level] = null;
            if (path[copiedIndex] != null) {
                exitCopied(path, level, object);
            }
        }

        @Override
        Object key(final Object[] path, final int level) {
            return path[level];
        }

        @Override
        Map<Object, Object> newMap() {
            return new IdentityHashMap<>(2 * LEVELS);
        }
    }

    /**
     * Tracks pairs of objects, where a pair also matches its swapped pair.
     */
    static final class ForPairs extends CycleGuard {

        /**
         * Constructs a guard for unordered identity pairs.
         */
        private ForPairs() {
            super(2);
        }

        /**
         * Enters a pair of objects.
         *
         * @param path the path array of this thread, from {@link #path()}.
         * @param lhs  the non-null left-hand object.
         * @param rhs  the non-null right-hand object.
         * @return the level to pass to {@link #exit(Object[], int, Object, Object)}, or {@link #CYCLE} if the pair, in either order, is already on the path, in
         *         which case {@link #exit(Object[], int, Object, Object)} must not be called.
         */
        int enter(final Object[] path, final Object lhs, final Object rhs) {
            if (path[copiedIndex - 2] != null) {
                return enterDeep(path, new PairKey(lhs, rhs));
            }
            int index = 0;
            for (Object left; (left = path[index]) != null; index += 2) {
                if (isSamePair(left, path[index + 1], lhs, rhs)) {
                    return CYCLE;
                }
            }
            path[index] = lhs;
            path[index + 1] = rhs;
            return index / 2;
        }

        /**
         * Exits a pair of objects entered at the given level.
         *
         * @param path  the path array passed to {@link #enter(Object[], Object, Object)}.
         * @param level the level returned by {@link #enter(Object[], Object, Object)}.
         * @param lhs   the left-hand object passed to {@link #enter(Object[], Object, Object)}.
         * @param rhs   the right-hand object passed to {@link #enter(Object[], Object, Object)}.
         */
        void exit(final Object[] path, final int level, final Object lhs, final Object rhs) {
            if (level == DEEP) {
                map(path).remove(new PairKey(lhs, rhs));
                return;
            }
            path[2 * level] = null;
            path[2 * level + 1] = null;
            if (path[copiedIndex] != null) {
                exitCopied(path, level, new PairKey(lhs, rhs));
            }
        }

        @Override
        Object key(final Object[] path, final int level) {
            return new PairKey(path[2 * level], path[2 * level + 1]);
        }

        @Override
        Map<Object, Object> newMap() {
            return new HashMap<>(4 * LEVELS);
        }
    }

    /**
     * An identity-based key for a pair of objects on a path deeper than {@link CycleGuard#LEVELS} levels, equal to the same pair in either order.
     */
    private static final class PairKey {

        private final Object left;
        private final Object right;
        private final int hash;

        /**
         * Constructs a key for an unordered identity pair.
         *
         * @param left the left object.
         * @param right the right object.
         */
        PairKey(final Object left, final Object right) {
            this.left = left;
            this.right = right;
            // Symmetric, so that a pair and its swapped pair have the same hash code.
            this.hash = System.identityHashCode(left) + System.identityHashCode(right);
        }

        @Override
        public boolean equals(final Object obj) {
            if (!(obj instanceof PairKey)) {
                return false;
            }
            final PairKey other = (PairKey) obj;
            return isSamePair(left, right, other.left, other.right);
        }

        @Override
        public int hashCode() {
            return hash;
        }
    }

    /**
     * Returned by {@code enter} when the object or pair is already on the current path.
     */
    static final int CYCLE = -1;

    /**
     * The number of path levels kept in the per-thread array.
     */
    static final int LEVELS = 32;

    /**
     * Returned by {@code enter} for a level deeper than {@link #LEVELS}, tracked in the map.
     */
    private static final int DEEP = LEVELS;

    /**
     * Tests whether two pairs contain the same object references in either order.
     *
     * @param left1 the left object of the first pair.
     * @param right1 the right object of the first pair.
     * @param left2 the left object of the second pair.
     * @param right2 the right object of the second pair.
     * @return whether the pairs match by identity in either order.
     */
    private static boolean isSamePair(final Object left1, final Object right1, final Object left2, final Object right2) {
        return left1 == left2 && right1 == right2 || left1 == right2 && right1 == left2;
    }

    /**
     * Creates a guard for single objects.
     *
     * @return a new guard for single objects.
     */
    static ForObjects ofObjects() {
        return new ForObjects();
    }

    /**
     * Creates a guard for pairs of objects.
     *
     * @return a new guard for pairs of objects.
     */
    static ForPairs ofPairs() {
        return new ForPairs();
    }

    /**
     * The index in the path array of the number of leading levels copied into the map, stored as a cached {@link Integer}, or {@code null} for none.
     */
    final int copiedIndex;

    /**
     * The index of the optional map, which is absent before the first deep entry and after the outermost exit.
     */
    private final int mapIndex;

    /**
     * The per-thread path array: {@link #LEVELS} levels of one object or one pair each, contiguous from index 0, then the copied count and the map.
     */
    private final ThreadLocal<Object[]> path;

    /**
     * Constructs a guard with the given number of array slots per level.
     *
     * @param width one for objects or two for pairs.
     */
    private CycleGuard(final int width) {
        this.copiedIndex = width * LEVELS;
        this.mapIndex = copiedIndex + 1;
        this.path = ThreadLocal.withInitial(() -> new Object[mapIndex + 1]);
    }

    /**
     * Counts the references held for this thread, for tests. This is zero whenever no level is entered in this thread.
     *
     * @return the number of non-null path array entries, plus the size of the map if present.
     */
    final int countReferences() {
        final Object[] path = path();
        int count = 0;
        for (final Object entry : path) {
            if (entry != null) {
                count++;
            }
        }
        final Map<Object, Object> map = map(path);
        return map == null ? count : count + map.size();
    }

    /**
     * Copies the array levels not yet in the map into it, then adds the given key.
     *
     * @param path the path array of this thread, with all array levels in use.
     * @param key  the key of the level being entered.
     * @return {@link #DEEP}, or {@link #CYCLE} if the key is already in the map.
     */
    final int enterDeep(final Object[] path, final Object key) {
        Map<Object, Object> map = map(path);
        if (map == null) {
            map = newMap();
            path[mapIndex] = map;
        }
        final Object copied = path[copiedIndex];
        if (copied == null || (Integer) copied < LEVELS) {
            for (int level = copied == null ? 0 : (Integer) copied; level < LEVELS; level++) {
                map.put(key(path, level), Boolean.TRUE);
            }
            path[copiedIndex] = LEVELS;
        }
        return map.put(key, Boolean.TRUE) == null ? DEEP : CYCLE;
    }

    /**
     * Removes an exiting array level from the map if a deeper level copied it there. Shallow entries added after unwinding need not be in the map yet;
     * {@link #enterDeep(Object[], Object)} copies the missing prefix before the next deep entry. The map is dropped at the outermost exit.
     *
     * @param path  the path array of this thread.
     * @param level the exiting level.
     * @param key   the key of the exiting level.
     */
    final void exitCopied(final Object[] path, final int level, final Object key) {
        if ((Integer) path[copiedIndex] > level) {
            if (level == 0) {
                path[copiedIndex] = null;
                path[mapIndex] = null;
            } else {
                map(path).remove(key);
                path[copiedIndex] = level;
            }
        }
    }

    /**
     * Gets the map key for an array level.
     *
     * @param path  the path array of this thread.
     * @param level the array level.
     * @return the object for single objects, or a {@link PairKey} for pairs.
     */
    abstract Object key(Object[] path, int level);

    /**
     * Gets the map associated with a path array.
     *
     * @param path the path array of this thread.
     * @return the map, or {@code null} if none is retained.
     */
    @SuppressWarnings("unchecked")
    final Map<Object, Object> map(final Object[] path) {
        return (Map<Object, Object>) path[mapIndex];
    }

    /**
     * Creates the map for levels deeper than {@link #LEVELS}.
     *
     * @return an identity-keyed map for single objects, or a map keyed by {@link PairKey} for pairs.
     */
    abstract Map<Object, Object> newMap();

    /**
     * Gets the path array of this thread, allocating it if necessary, to pass to {@code enter} and {@code exit}.
     *
     * @return the path array of this thread.
     */
    final Object[] path() {
        return path.get();
    }
}
