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
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests the {@link CycleGuard} use of each builder on cyclic paths shorter than, at, and longer than {@link CycleGuard#LEVELS}.
 */
class BuilderCycleGuardTest extends AbstractLangTest {

    /**
     * Throws from every method that a builder calls on it.
     */
    static final class Bomb implements Comparable<Bomb> {

        @Override
        public int compareTo(final Bomb o) {
            throw new IllegalStateException();
        }

        @Override
        public boolean equals(final Object obj) {
            throw new IllegalStateException();
        }

        @Override
        public int hashCode() {
            throw new IllegalStateException();
        }
    }

    /**
     * A node of a ring whose methods delegate to the builders.
     */
    static final class Node implements Comparable<Node>, Diffable<Node> {

        final int label;
        Object next;

        Node(final int label) {
            this.label = label;
        }

        @Override
        public int compareTo(final Node o) {
            return new CompareToBuilder().append(label, o.label).append(next, o.next).toComparison();
        }

        @Override
        public DiffResult<Node> diff(final Node o) {
            return ReflectionDiffBuilder.<Node>builder().setDiffBuilder(DiffBuilder.<Node>builder().setLeft(this).setRight(o).build()).build().build();
        }

        @Override
        public boolean equals(final Object obj) {
            return EqualsBuilder.reflectionEquals(this, obj, false);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this, false);
        }

        @Override
        public String toString() {
            return "Node " + label;
        }
    }

    private static void assertNoReferences() {
        assertEquals(0, CompareToBuilder.getCycleGuard().countReferences());
        assertEquals(0, EqualsBuilder.getCycleGuard().countReferences());
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
        assertEquals(0, HashCodeBuilder.getReflectionGuard().countReferences());
        assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences());
    }

    /**
     * Creates a ring of nodes labeled 0 to size - 1, except that the last node has the given label.
     */
    private static Node ring(final int size, final int lastLabel) {
        final Node[] nodes = new Node[size];
        for (int i = 0; i < size; i++) {
            nodes[i] = new Node(i == size - 1 ? lastLabel : i);
        }
        for (int i = 0; i < size; i++) {
            nodes[i].next = nodes[(i + 1) % size];
        }
        return nodes[0];
    }

    /**
     * Creates a chain of nodes labeled 0 to size - 1 that ends in a {@link Bomb}.
     */
    private static Node chainToBomb(final int size) {
        final Node head = new Node(0);
        Node node = head;
        for (int i = 1; i < size; i++) {
            final Node next = new Node(i);
            node.next = next;
            node = next;
        }
        node.next = new Bomb();
        return head;
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 2, 31, 32, 33, 34, 100 })
    void compareToRing(final int size) {
        assertEquals(0, ring(size, size - 1).compareTo(ring(size, size - 1)));
        assertTrue(ring(size, size - 1).compareTo(ring(size, size + 1)) < 0);
        assertTrue(ring(size, size + 1).compareTo(ring(size, size - 1)) > 0);
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).compareTo(chainToBomb(size)));
        assertNoReferences();
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 2, 31, 32, 33, 34, 100 })
    void diffRing(final int size) {
        assertEquals(0, ring(size, size - 1).diff(ring(size, size - 1)).getNumberOfDiffs());
        assertEquals(size == 1 ? 2 : 1, ring(size, size - 1).diff(ring(size, size + 1)).getNumberOfDiffs());
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).diff(chainToBomb(size)));
        assertNoReferences();
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 2, 31, 32, 33, 34, 100 })
    void equalsArrayRing(final int size) {
        // Arrays that contain themselves at the given depth.
        final Object[] left = new Object[1];
        final Object[] right = new Object[1];
        Object[] l = left;
        Object[] r = right;
        for (int i = 1; i < size; i++) {
            final Object[] nl = new Object[1];
            final Object[] nr = new Object[1];
            l[0] = nl;
            r[0] = nr;
            l = nl;
            r = nr;
        }
        l[0] = left;
        r[0] = right;
        assertTrue(new EqualsBuilder().append(left, right).isEquals());
        r[0] = new Object[] { "x" };
        assertFalse(new EqualsBuilder().append(left, right).isEquals());
        assertNoReferences();
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 2, 31, 32, 33, 34, 100 })
    void equalsRing(final int size) {
        assertTrue(ring(size, size - 1).equals(ring(size, size - 1)));
        assertFalse(ring(size, size - 1).equals(ring(size, size + 1)));
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).equals(chainToBomb(size)));
        assertNoReferences();
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 2, 31, 32, 33, 34, 100 })
    void hashCodeRing(final int size) {
        final Node ring = ring(size, size - 1);
        assertEquals(ring.hashCode(), ring.hashCode());
        assertEquals(ring.hashCode(), ring(size, size - 1).hashCode());
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).hashCode());
        assertNoReferences();
    }
}
