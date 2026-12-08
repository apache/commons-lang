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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Random;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests {@link CycleGuard}.
 */
class CycleGuardTest extends AbstractLangTest {

    /**
     * An entered level, as recorded by the test.
     */
    private static final class Entry {

        final Object lhs;
        final Object rhs;
        final int level;

        Entry(final Object lhs, final Object rhs, final int level) {
            this.lhs = lhs;
            this.rhs = rhs;
            this.level = level;
        }

        boolean matchesObject(final Object object) {
            return lhs == object;
        }

        boolean matchesPair(final Object left, final Object right) {
            return lhs == left && rhs == right || lhs == right && rhs == left;
        }
    }

    private static Object[] newObjects(final int count) {
        final Object[] objects = new Object[count];
        for (int i = 0; i < count; i++) {
            objects[i] = new Object();
        }
        return objects;
    }

    private static void exit(final CycleGuard guard, final Entry entry) {
        if (guard instanceof CycleGuard.ForPairs) {
            ((CycleGuard.ForPairs) guard).exit(guard.path(), entry.level, entry.lhs, entry.rhs);
        } else {
            ((CycleGuard.ForObjects) guard).exit(guard.path(), entry.level, entry.lhs);
        }
    }

    private static void exitAll(final CycleGuard guard, final List<Entry> stack) {
        while (!stack.isEmpty()) {
            exit(guard, stack.remove(stack.size() - 1));
        }
    }

    private static Entry enterObject(final CycleGuard.ForObjects guard, final List<Entry> stack, final Object object) {
        final boolean expectCycle = stack.stream().anyMatch(e -> e.matchesObject(object));
        final int level = guard.enter(guard.path(), object);
        assertEquals(expectCycle, level == CycleGuard.CYCLE, () -> "depth " + stack.size());
        if (level == CycleGuard.CYCLE) {
            return null;
        }
        final Entry entry = new Entry(object, null, level);
        stack.add(entry);
        return entry;
    }

    private static Entry enterPair(final CycleGuard.ForPairs guard, final List<Entry> stack, final Object lhs, final Object rhs) {
        final boolean expectCycle = stack.stream().anyMatch(e -> e.matchesPair(lhs, rhs));
        final int level = guard.enter(guard.path(), lhs, rhs);
        assertEquals(expectCycle, level == CycleGuard.CYCLE, () -> "depth " + stack.size());
        if (level == CycleGuard.CYCLE) {
            return null;
        }
        final Entry entry = new Entry(lhs, rhs, level);
        stack.add(entry);
        return entry;
    }

    /**
     * Walks the path up and down at random, mostly around the end of the path array, and checks each {@code enter} against a stack of the entered levels.
     */
    private static void randomWalk(final CycleGuard guard, final int poolSize, final long seed) {
        final Random random = new Random(seed);
        final Object[] pool = newObjects(poolSize);
        final List<Entry> stack = new ArrayList<>();
        for (int step = 0; step < 50_000; step++) {
            final int depth = stack.size();
            // Drift towards the end of the path array, so that the walk crosses it often.
            final double pushProbability = depth < CycleGuard.LEVELS - 4 ? 0.7 : depth > CycleGuard.LEVELS + 8 ? 0.3 : 0.5;
            if (depth > 0 && random.nextDouble() >= pushProbability) {
                exit(guard, stack.remove(depth - 1));
                if (stack.isEmpty()) {
                    assertEquals(0, guard.countReferences());
                }
            } else if (guard instanceof CycleGuard.ForPairs) {
                enterPair((CycleGuard.ForPairs) guard, stack, pool[random.nextInt(poolSize)], pool[random.nextInt(poolSize)]);
            } else {
                enterObject((CycleGuard.ForObjects) guard, stack, pool[random.nextInt(poolSize)]);
            }
        }
        exitAll(guard, stack);
        assertEquals(0, guard.countReferences());
    }

    @ParameterizedTest
    @ValueSource(ints = { 0, 1, 31, 32, 33, 100 })
    void objectMembershipMatchesActivePath(final int depth) {
        final CycleGuard.ForObjects guard = CycleGuard.ofObjects();
        final List<Entry> stack = new ArrayList<>();
        final Object[] objects = newObjects(depth);
        try {
            for (final Object object : objects) {
                enterObject(guard, stack, object);
            }
            for (final Object object : objects) {
                assertTrue(guard.contains(object));
            }
            assertFalse(guard.contains(new Object()));
        } finally {
            exitAll(guard, stack);
        }
        for (final Object object : objects) {
            assertFalse(guard.contains(object));
        }
        assertEquals(0, guard.countReferences());
    }

    @Test
    void objectMembershipIncludesEntriesOutsideCopiedPrefix() {
        final CycleGuard.ForObjects guard = CycleGuard.ofObjects();
        final List<Entry> stack = new ArrayList<>();
        final Object[] objects = newObjects(CycleGuard.LEVELS + 2);
        try {
            for (final Object object : objects) {
                enterObject(guard, stack, object);
            }
            while (stack.size() >= CycleGuard.LEVELS) {
                exit(guard, stack.remove(stack.size() - 1));
            }
            final Object replacement = new Object();
            enterObject(guard, stack, replacement);
            // The array is full again, but the retained map has not copied this replacement yet.
            assertTrue(guard.contains(replacement));
            assertFalse(guard.contains(objects[CycleGuard.LEVELS - 1]));
            enterObject(guard, stack, new Object());
            for (final Entry entry : stack) {
                assertTrue(guard.contains(entry.lhs));
            }
            assertFalse(guard.contains(objects[CycleGuard.LEVELS - 1]));
        } finally {
            exitAll(guard, stack);
        }
        assertEquals(0, guard.countReferences());
    }

    @ParameterizedTest
    @ValueSource(longs = { 1, 2, 3, 42 })
    void randomWalkObjectsMatchesStack(final long seed) {
        randomWalk(CycleGuard.ofObjects(), 200, seed);
    }

    @ParameterizedTest
    @ValueSource(longs = { 1, 2, 3, 42 })
    void randomWalkPairsMatchesStack(final long seed) {
        randomWalk(CycleGuard.ofPairs(), 20, seed);
    }

    @ParameterizedTest
    @ValueSource(ints = { 0, 1, 31, 32, 33, 100 })
    void enteredObjectIsCycleAtAnyDepth(final int depth) {
        final CycleGuard.ForObjects guard = CycleGuard.ofObjects();
        final List<Entry> stack = new ArrayList<>();
        final Object[] prefix = newObjects(depth);
        for (final Object object : prefix) {
            enterObject(guard, stack, object);
        }
        final Object object = new Object();
        enterObject(guard, stack, object);
        assertEquals(CycleGuard.CYCLE, guard.enter(guard.path(), object));
        for (final Object entered : prefix) {
            assertEquals(CycleGuard.CYCLE, guard.enter(guard.path(), entered));
        }
        assertTrue(guard.countReferences() > depth);
        exitAll(guard, stack);
        assertEquals(0, guard.countReferences());
    }

    @ParameterizedTest
    @ValueSource(ints = { 0, 1, 31, 32, 33, 100 })
    void swappedPairIsCycleAtAnyDepth(final int depth) {
        final CycleGuard.ForPairs guard = CycleGuard.ofPairs();
        final List<Entry> stack = new ArrayList<>();
        final Object[] prefix = newObjects(2 * depth);
        for (int i = 0; i < depth; i++) {
            enterPair(guard, stack, prefix[2 * i], prefix[2 * i + 1]);
        }
        final Object lhs = new Object();
        final Object rhs = new Object();
        enterPair(guard, stack, lhs, rhs);
        assertEquals(CycleGuard.CYCLE, guard.enter(guard.path(), lhs, rhs));
        assertEquals(CycleGuard.CYCLE, guard.enter(guard.path(), rhs, lhs));
        // A pair that shares only one object is not a cycle.
        assertNotNull(enterPair(guard, stack, lhs, new Object()));
        for (int i = 0; i < depth; i++) {
            assertEquals(CycleGuard.CYCLE, guard.enter(guard.path(), prefix[2 * i + 1], prefix[2 * i]));
        }
        exitAll(guard, stack);
        assertEquals(0, guard.countReferences());
    }

    @Test
    void sameObjectPair() {
        final CycleGuard.ForPairs guard = CycleGuard.ofPairs();
        final List<Entry> stack = new ArrayList<>();
        final Object object = new Object();
        enterPair(guard, stack, object, object);
        assertEquals(CycleGuard.CYCLE, guard.enter(guard.path(), object, object));
        exitAll(guard, stack);
        assertEquals(0, guard.countReferences());
    }

    /**
     * Crosses the end of the path array repeatedly from different depths, checking that exited levels are no longer reported and entered ones still are.
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void repeatedCrossingOfPathArrayEnd(final boolean pairs) {
        final CycleGuard guard = pairs ? CycleGuard.ofPairs() : CycleGuard.ofObjects();
        final List<Entry> stack = new ArrayList<>();
        final List<Object> exited = new ArrayList<>();
        for (int round = 0; round < 10; round++) {
            final int base = CycleGuard.LEVELS - 1 - round % 4;
            while (stack.size() > base) {
                final Entry entry = stack.remove(stack.size() - 1);
                exited.add(entry.lhs);
                exit(guard, entry);
            }
            while (stack.size() < CycleGuard.LEVELS + 3) {
                final Object object = new Object();
                if (pairs) {
                    enterPair((CycleGuard.ForPairs) guard, stack, object, object);
                } else {
                    enterObject((CycleGuard.ForObjects) guard, stack, object);
                }
            }
            for (final Object object : exited) {
                final int level = enterSelf(guard, object);
                assertNotEquals(CycleGuard.CYCLE, level);
                exit(guard, new Entry(object, object, level));
            }
            for (final Entry entry : stack) {
                assertEquals(CycleGuard.CYCLE, enterSelf(guard, entry.lhs));
            }
        }
        exitAll(guard, stack);
        assertEquals(0, guard.countReferences());
    }

    /**
     * Enters an object, or the pair of an object with itself.
     */
    private static int enterSelf(final CycleGuard guard, final Object object) {
        if (guard instanceof CycleGuard.ForPairs) {
            return ((CycleGuard.ForPairs) guard).enter(guard.path(), object, object);
        }
        return ((CycleGuard.ForObjects) guard).enter(guard.path(), object);
    }
}
