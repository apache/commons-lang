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
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Comparator;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;
import org.junitpioneer.jupiter.ClearSystemProperty;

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
     * Throws from a field comparison while the recursive diff guard remains active.
     */
    private static final class DiffBomb {
        private final DiffObservation observation;

        DiffBomb(final DiffObservation observation) {
            this.observation = observation;
        }

        @Override
        public boolean equals(final Object other) {
            observation.record();
            if (observation.failure != null) {
                observation.failure.run();
            }
            return other instanceof DiffBomb;
        }

        @Override
        public int hashCode() {
            return 0;
        }
    }

    /**
     * Re-enters reflection diff from field equality, with its initial equality shortcut disabled.
     */
    private static final class DiffNode implements Diffable<DiffNode> {
        private final int label;
        private Object next;
        private final transient DiffObservation observation;

        DiffNode(final int label, final DiffObservation observation) {
            this.label = label;
            this.observation = observation;
        }

        @Override
        public DiffResult<DiffNode> diff(final DiffNode other) {
            return ReflectionDiffBuilder.<DiffNode>builder().setDiffBuilder(DiffBuilder.<DiffNode>builder()
                    .setLeft(this).setRight(other).setTestObjectsEquals(false).build()).build().build();
        }

        @Override
        public boolean equals(final Object other) {
            observation.record();
            return other instanceof DiffNode && diff((DiffNode) other).getNumberOfDiffs() == 0;
        }

        @Override
        public int hashCode() {
            return label;
        }
    }

    /**
     * Records traversal depth without becoming a field included in the diff.
     */
    private static final class DiffObservation {
        int maxReferences;
        Runnable failure;

        void record() {
            maxReferences = Math.max(maxReferences, ReflectionDiffBuilder.getCycleGuard().countReferences());
        }
    }

    /**
     * Keeps the recursive link in a superclass so the cycle and failure tests exercise inherited fields.
     */
    static class Link {
        Object next;
    }

    /**
     * A node of a ring whose methods delegate to the builders.
     */
    static final class Node extends Link implements Comparable<Node>, Diffable<Node> {

        final int label;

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
        assertEquals(0, DiffBuilder.getEqualsGuard().countReferences());
        assertEquals(0, EqualsBuilder.getCycleGuard().countReferences());
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
        assertEquals(0, HashCodeBuilder.getReflectionGuard().countReferences());
        assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences());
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

    /**
     * Creates a diff chain whose last field is either a back reference or an error-injecting object.
     */
    private static DiffNode diffChain(final int size, final int lastLabel, final boolean ring, final DiffObservation observation) {
        final DiffNode head = new DiffNode(size == 1 ? lastLabel : 0, observation);
        DiffNode node = head;
        for (int i = 1; i < size; i++) {
            final DiffNode next = new DiffNode(i == size - 1 ? lastLabel : i, observation);
            node.next = next;
            node = next;
        }
        node.next = ring ? head : new DiffBomb(observation);
        return head;
    }

    /**
     * Supplies path sizes below, at, and above the array capacity of {@link CycleGuard}.
     *
     * @return the path sizes to test.
     */
    static int[] pathSizes() {
        final int levels = CycleGuard.LEVELS;
        return new int[] { 1, 2, levels - 1, levels, levels + 1, levels + 2, 100 };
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

    @ParameterizedTest
    @MethodSource("pathSizes")
    void compareToRing(final int size) {
        assertEquals(0, ring(size, size - 1).compareTo(ring(size, size - 1)));
        assertTrue(ring(size, size - 1).compareTo(ring(size, size + 1)) < 0);
        assertTrue(ring(size, size + 1).compareTo(ring(size, size - 1)) > 0);
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).compareTo(chainToBomb(size)));
        assertNoReferences();
    }

    @ParameterizedTest
    @MethodSource("pathSizes")
    void compareToRingWithDelegatingComparator(final int size) {
        final Comparator<Node> byLabel = Comparator.comparingInt(node -> node.label);
        final Comparator<Node> comparator = new Comparator<Node>() {
            @Override
            public int compare(final Node left, final Node right) {
                // Follow the ring until the same comparison recurs, then delegate each pair to the label comparator.
                return new CompareToBuilder().append(left.next, right.next, this).append(left, right, byLabel).toComparison();
            }
        };
        final Node left = ring(size, size - 1);
        final Node right = ring(size, size + 1);
        assertTrue(new CompareToBuilder().append(left, right, comparator).toComparison() < 0);
        assertNoReferences();
    }

    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void diffInitialEqualityCanUseReflectionDiff() {
        final DiffObservation observation = new DiffObservation();
        final DiffNode left = new DiffNode(1, observation);
        final DiffNode right = new DiffNode(2, observation);
        assertFalse(left.equals(right));
        final DiffBuilder<DiffNode> builder = DiffBuilder.<DiffNode>builder().setLeft(left).setRight(right).build();
        final DiffResult<DiffNode> result = builder.append("label", left.label, right.label).build();
        assertEquals(1, result.getNumberOfDiffs());
        assertEquals("label", result.getDiffs().get(0).getFieldName());
        assertNoReferences();
    }

    @Test
    void diffInitialEqualityGuardsSwappedPairAndReleasesItAfterFailure() {
        final DiffObservation observation = new DiffObservation();
        final DiffBomb left = new DiffBomb(observation);
        final DiffBomb right = new DiffBomb(observation);
        final DiffBuilder.Builder<DiffBomb> builder = DiffBuilder.<DiffBomb>builder().setLeft(left).setRight(right);
        final IllegalStateException failure = new IllegalStateException();
        observation.failure = () -> {
            assertTrue(DiffBuilder.<DiffBomb>builder().setLeft(right).setRight(left).build().isTriviallyEqual());
            throw failure;
        };
        assertSame(failure, assertThrows(IllegalStateException.class, builder::build));
        assertNoReferences();
    }

    @ParameterizedTest
    @MethodSource("pathSizes")
    void diffRing(final int size) {
        assertEquals(0, ring(size, size - 1).diff(ring(size, size - 1)).getNumberOfDiffs());
        assertEquals(size == 1 ? 2 : 1, ring(size, size - 1).diff(ring(size, size + 1)).getNumberOfDiffs());
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).diff(chainToBomb(size)));
        assertNoReferences();
    }

    @ParameterizedTest
    @MethodSource("pathSizes")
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
    @MethodSource("pathSizes")
    void equalsRing(final int size) {
        assertTrue(ring(size, size - 1).equals(ring(size, size - 1)));
        assertFalse(ring(size, size - 1).equals(ring(size, size + 1)));
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).equals(chainToBomb(size)));
        assertNoReferences();
    }

    @ParameterizedTest
    @MethodSource("pathSizes")
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void hashCodeRing(final int size) {
        final Node ring = ring(size, size - 1);
        // Each node contributes (17 * 37 + label) * 37, and the repeated head contributes zero.
        final int expected = size * 17 * 37 * 37 + 37 * size * (size - 1) / 2;
        assertEquals(expected, ring.hashCode());
        assertEquals(expected, ring(size, size - 1).hashCode());
        assertNoReferences();
        assertThrows(IllegalStateException.class, () -> chainToBomb(size).hashCode());
        assertNoReferences();
    }

    @ParameterizedTest
    @MethodSource("pathSizes")
    void recursiveDiffFailureReleasesReferences(final int size) {
        final DiffObservation observation = new DiffObservation();
        final DiffNode left = diffChain(size, size - 1, false, observation);
        final DiffNode right = diffChain(size, size - 1, false, observation);
        final IllegalStateException failure = new IllegalStateException();
        observation.failure = () -> {
            throw failure;
        };
        assertSame(failure, assertThrows(IllegalStateException.class, () -> left.diff(right)));
        if (size > CycleGuard.LEVELS) {
            assertTrue(observation.maxReferences > 2 * CycleGuard.LEVELS, "The failure must escape while the map is in use");
        }
        assertNoReferences();
        final AssertionError error = new AssertionError();
        observation.failure = () -> {
            throw error;
        };
        assertSame(error, assertThrows(AssertionError.class, () -> left.diff(right)));
        assertNoReferences();
        observation.failure = null;
        assertEquals(0, left.diff(right).getNumberOfDiffs());
        assertNoReferences();
    }

    @ParameterizedTest
    @MethodSource("pathSizes")
    void recursiveDiffRing(final int size) {
        final DiffObservation observation = new DiffObservation();
        final DiffNode left = diffChain(size, size - 1, true, observation);
        final DiffNode right = diffChain(size, size - 1, true, observation);
        assertEquals(0, left.diff(right).getNumberOfDiffs());
        if (size > CycleGuard.LEVELS) {
            assertTrue(observation.maxReferences > 2 * CycleGuard.LEVELS, "The diff guard must reach its map");
        }
        assertNoReferences();
        assertEquals(1, left.diff(diffChain(size, size + 1, true, observation)).getNumberOfDiffs());
        assertNoReferences();
    }
}
