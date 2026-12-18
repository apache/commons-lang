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
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Random;
import java.util.Set;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.ClearSystemProperty;

/**
 * Tests cycles in {@link HashCodeBuilder} and cleanup of its separate append and reflection guards.
 *
 * <p>
 * Direct, reflective, and mixed traversals must cut cycles at the first repetition while preserving hashes for acyclic paths and releasing tracked objects.
 * </p>
 */
class HashCodeBuilderCycleTest {

    static final class AppendingNode {

        final String name = "appending";
        Object peer;

        @Override
        public boolean equals(final Object obj) {
            return this == obj;
        }

        @Override
        public int hashCode() {
            return new HashCodeBuilder(17, 37).append(name).append(peer).toHashCode();
        }
    }

    static class CyclicNode {

        final String label;
        CyclicNode peer;

        CyclicNode(final String label) {
            this.label = label;
        }

        @Override
        public boolean equals(final Object o) {
            return o instanceof CyclicNode && label.equals(((CyclicNode) o).label);
        }

        @Override
        public int hashCode() {
            return new HashCodeBuilder(17, 37).append(label).append(peer).toHashCode();
        }
    }

    /**
     * Counts {@code hashCode()} calls and appends all peers.
     */
    static final class FanOutNode {
        static int calls;
        final List<Object> peers = new ArrayList<>();

        @Override
        public boolean equals(final Object obj) {
            return this == obj;
        }

        @Override
        public int hashCode() {
            calls++;
            final HashCodeBuilder builder = new HashCodeBuilder(17, 37);
            peers.forEach(builder::append);
            return builder.toHashCode();
        }
    }

    /**
     * Records the references held by cycle detection while its own {@code hashCode()} runs.
     */
    static final class ProbeNode {
        int observed = -1;

        @Override
        public boolean equals(final Object obj) {
            return this == obj;
        }

        @Override
        public int hashCode() {
            observed = HashCodeBuilder.getAppendGuard().countReferences();
            return 1;
        }
    }

    static final class ReflectiveNode {

        final String name = "reflective";
        Object peer;

        @Override
        public boolean equals(final Object obj) {
            return this == obj;
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }
    }

    static class ThrowingNode {

        @Override
        public boolean equals(final Object obj) {
            return this == obj;
        }

        @Override
        public int hashCode() {
            throw new IllegalStateException("boom");
        }
    }

    /** Values produced by 3.22.0. */
    private static final int REFLECTIVE_HASH = -1981781055;

    private static final int APPENDING_HASH = -655147950;

    private static CyclicNode chain(final int length) {
        final CyclicNode head = new CyclicNode("0");
        CyclicNode node = head;
        for (int i = 1; i < length; i++) {
            node.peer = new CyclicNode(Integer.toString(i));
            node = node.peer;
        }
        return head;
    }

    /**
     * Computes the hash code of an acyclic chain the way {@link CyclicNode#hashCode()} defines it, without HashCodeBuilder's cycle guard.
     */
    private static int expectedChainHash(final CyclicNode node) {
        if (node == null) {
            return 0;
        }
        return (17 * 37 + node.label.hashCode()) * 37 + expectedChainHash(node.peer);
    }

    private static int expectedFanOutHash(final FanOutNode node) {
        return expectedFanOutHash(node, Collections.newSetFromMap(new IdentityHashMap<>()));
    }

    /**
     * Computes {@code node.hashCode()} for a {@link FanOutNode} graph without HashCodeBuilder: each appended peer already on the path of appended objects
     * contributes zero. The node itself is not appended, so it is not on the path.
     */
    private static int expectedFanOutHash(final FanOutNode node, final Set<Object> path) {
        int total = 17;
        for (final Object peer : node.peers) {
            int peerHash = 0;
            if (peer != null && path.add(peer)) {
                peerHash = expectedFanOutHash((FanOutNode) peer, path);
                path.remove(peer);
            }
            total = total * 37 + peerHash;
        }
        return total;
    }

    /**
     * Builds {@code length} nested single-element arrays where the last one points back at the array at {@code backTo}.
     */
    private static Object[] nestedArrayCycle(final int length, final int backTo) {
        final Object[][] arrays = new Object[length][1];
        for (int i = 0; i < length - 1; i++) {
            arrays[i][0] = arrays[i + 1];
        }
        arrays[length - 1][0] = arrays[backTo];
        return arrays[0];
    }

    /**
     * Wraps an object in append-only nodes, each contributing {@code 17 * 37} to the hash.
     *
     * @param leaf the final object.
     * @param count the number of wrappers.
     * @return the head of the chain.
     */
    private static Object wrapInAppendNodes(final Object leaf, final int count) {
        Object node = leaf;
        for (int i = 0; i < count; i++) {
            final FanOutNode parent = new FanOutNode();
            parent.peers.add(node);
            node = parent;
        }
        return node;
    }

    @Test
    void acyclicChainProducesValue() {
        final CyclicNode a = new CyclicNode("a");
        final CyclicNode b = new CyclicNode("b");
        a.peer = b; // b.peer is null, no cycle
        assertNotEquals(0, a.hashCode());
    }

    /**
     * A child failure must unwind only the failed branch, leaving ancestors registered while hashing retries and continues through a sibling.
     */
    @ParameterizedTest
    @ValueSource(ints = { 30, 31, 32, 33 })
    void appendCanRecoverInsideActiveAncestor(final int prefixLength) {
        for (final int childLength : new int[] { 0, 3, 40 }) {
            final int[] calls = { 0 };
            final IllegalStateException failure = new IllegalStateException("test failure");
            final Object leaf = new Object() {
                @Override
                public boolean equals(final Object other) {
                    return this == other;
                }

                @Override
                public int hashCode() {
                    if (++calls[0] == 1) {
                        throw failure;
                    }
                    return 47;
                }
            };
            final Object child = wrapInAppendNodes(leaf, childLength);
            final Object[] root = new Object[1];
            final Object recovering = new Object() {
                @Override
                public boolean equals(final Object other) {
                    return this == other;
                }

                @Override
                public int hashCode() {
                    final HashCodeBuilder builder = new HashCodeBuilder();
                    assertSame(failure, assertThrows(IllegalStateException.class, () -> builder.append(child)));
                    assertTrue(HashCodeBuilder.getAppendGuard().contains(this));
                    assertTrue(HashCodeBuilder.getAppendGuard().contains(root[0]));
                    return builder.append(child).append(root[0]).append("sibling").toHashCode();
                }
            };
            root[0] = wrapInAppendNodes(recovering, prefixLength);
            final int childHash = 47 + childLength * 17 * 37;
            final int recoveringHash = (17 * 37 + childHash) * 37 * 37 + "sibling".hashCode();
            final int expected = recoveringHash + (prefixLength + 1) * 17 * 37;
            assertEquals(expected, new HashCodeBuilder().append(root[0]).toHashCode());
            assertEquals(2, calls[0]);
            assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
            assertEquals(0, HashCodeBuilder.getReflectionGuard().countReferences());
        }
    }

    /**
     * Each thread has its own append path: concurrent hashing of the same deep graph must not see another thread's path as a cycle.
     */
    @Test
    void appendPathIsPerThread() throws Exception {
        final CyclicNode head = chain(100);
        final int expected = expectedChainHash(head);
        final int threads = 4;
        final ExecutorService executor = Executors.newFixedThreadPool(threads);
        try {
            final List<Future<?>> futures = new ArrayList<>();
            for (int t = 0; t < threads; t++) {
                futures.add(executor.submit(() -> {
                    for (int i = 0; i < 1_000; i++) {
                        assertEquals(expected, head.hashCode());
                    }
                    assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
                    return null;
                }));
            }
            for (final Future<?> future : futures) {
                future.get(1, TimeUnit.MINUTES);
            }
        } finally {
            executor.shutdownNow();
        }
    }

    /**
     * Cycle detection references every object on the current path while {@code append(Object)} runs, and nothing once it returns, including after
     * exceptions, at depths within and past the per-thread path array.
     */
    @Test
    void appendReferencesAreHeldOnlyDuringAppend() {
        for (final int depth : new int[] { 1, 31, 32, 33, 34, 100 }) {
            final FanOutNode head = new FanOutNode();
            FanOutNode node = head;
            for (int i = 1; i < depth; i++) {
                final FanOutNode next = new FanOutNode();
                node.peers.add(next);
                node = next;
            }
            final ProbeNode probe = new ProbeNode();
            node.peers.add(probe);
            new HashCodeBuilder().append(head);
            assertTrue(probe.observed > depth, () -> "depth " + depth + " observed " + probe.observed);
            assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences(), () -> "depth " + depth);
            node.peers.add(new ThrowingNode());
            assertThrows(IllegalStateException.class, () -> new HashCodeBuilder().append(head));
            assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences(), () -> "depth " + depth);
        }
    }

    @Test
    void appendReferencesAreReleased() {
        chain(300).hashCode();
        final CyclicNode self = new CyclicNode("self");
        self.peer = self;
        self.hashCode();
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
    }

    /**
     * A cycle that alternates between reflectionHashCode() and append(Object) is cut by whichever guard sees the repetition first.
     */
    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void cycleThroughReflectionHashCodeIsCut() {
        final ReflectiveNode reflective = new ReflectiveNode();
        final AppendingNode appending = new AppendingNode();
        reflective.peer = appending;
        appending.peer = reflective;
        final int r = reflective.hashCode();
        final int a = appending.hashCode();
        assertEquals(r, reflective.hashCode());
        assertEquals(a, appending.hashCode());
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
        assertEquals(REFLECTIVE_HASH, r);
        assertEquals(APPENDING_HASH, a);
    }
    @Test
    void cyclicPeerDoesNotOverflowStack() {
        final CyclicNode a = new CyclicNode("a");
        final CyclicNode b = new CyclicNode("b");
        a.peer = b;
        b.peer = a;
        assertNotEquals(0, a.hashCode());
    }

    @Test
    void deepAcyclicChainMatchesUnguardedHash() {
        // Crosses the end of the per-thread path array, so both the array and the identity set are exercised.
        for (final int length : new int[] { 1, 31, 32, 33, 300 }) {
            final CyclicNode head = chain(length);
            assertEquals(expectedChainHash(head), head.hashCode(), () -> "length " + length);
        }
    }

    @Test
    void deepExceptionInHashCodeDoesNotRetainReferences() {
        // The exception is thrown below the end of the per-thread path array.
        final FanOutNode head = new FanOutNode();
        FanOutNode node = head;
        for (int i = 0; i < 100; i++) {
            final FanOutNode next = new FanOutNode();
            node.peers.add(next);
            node = next;
        }
        node.peers.add(new ThrowingNode());
        assertThrows(IllegalStateException.class, head::hashCode);
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
        // The path is clean: hashing again behaves the same.
        assertThrows(IllegalStateException.class, head::hashCode);
    }

    @Test
    void deepNestedArrayCycleDoesNotOverflowStack() {
        // Cycle back to the start (inside the path array) and to a level past the end of the path array (in the identity set).
        for (final int backTo : new int[] { 0, 31, 32, 35, 99 }) {
            final Object[] head = nestedArrayCycle(100, backTo);
            assertEquals(17 * 37, new HashCodeBuilder(17, 37).append((Object) head).toHashCode(), () -> "backTo=" + backTo);
            assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
        }
    }

    @Test
    void exceptionInHashCodeDoesNotRetainReferences() {
        for (int i = 0; i < 200; i++) {
            assertThrows(IllegalStateException.class, () -> new HashCodeBuilder().append(new ThrowingNode()));
        }
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
    }

    /**
     * A parent with {@code k} children that each point back to the parent must be cut at the first repetition of an object on the append path, not explored
     * exponentially. The call counts and hash codes are those of 3.22.0.
     */
    @Test
    void fanOutCycleIsCutAtFirstRepetition() {
        final int[][] expected = { { 2, 7, 978095 }, { 3, 13, 1278805433 }, { 5, 31, -1154256581 } };
        for (final int[] e : expected) {
            final int k = e[0];
            final FanOutNode parent = new FanOutNode();
            for (int i = 0; i < k; i++) {
                final FanOutNode child = new FanOutNode();
                child.peers.add(parent);
                parent.peers.add(child);
            }
            FanOutNode.calls = 0;
            assertEquals(e[2], parent.hashCode(), () -> "k=" + k);
            assertEquals(e[1], FanOutNode.calls, () -> "k=" + k);
        }
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
    }

    @Test
    void longCycleDoesNotOverflowStack() {
        // A cycle longer than the per-thread path array.
        final CyclicNode head = chain(500);
        CyclicNode tail = head;
        while (tail.peer != null) {
            tail = tail.peer;
        }
        tail.peer = head;
        assertNotEquals(0, head.hashCode());
        // Deterministic.
        assertEquals(head.hashCode(), head.hashCode());
    }

    /**
     * Paths that repeatedly cross the end of the per-thread path array, with cycles back to objects inside and past it, match the first-repetition
     * semantics.
     */
    @Test
    void pathsCrossingPathArrayEndMatchFirstRepetition() {
        final Random random = new Random(42);
        for (int g = 0; g < 300; g++) {
            final int n = 20 + random.nextInt(60);
            final FanOutNode[] nodes = new FanOutNode[n];
            for (int i = 0; i < n; i++) {
                nodes[i] = new FanOutNode();
            }
            int skips = 0;
            for (int i = 0; i < n; i++) {
                if (i + 1 < n) {
                    nodes[i].peers.add(nodes[i + 1]);
                }
                if (i + 2 < n && skips < 6 && random.nextInt(8) == 0) {
                    // Reaches a node by two paths, so later levels see different path prefixes.
                    nodes[i].peers.add(nodes[i + 2]);
                    skips++;
                }
                if (random.nextInt(3) == 0) {
                    nodes[i].peers.add(nodes[random.nextInt(i + 1)]);
                }
                if (random.nextInt(10) == 0) {
                    nodes[i].peers.add(null);
                }
            }
            final int graph = g;
            assertEquals(expectedFanOutHash(nodes[0]), nodes[0].hashCode(), () -> "graph " + graph);
            assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences(), () -> "graph " + graph);
        }
    }

    /**
     * A node at the end of the path array with many children that each go deeper and point back into the path.
     */
    @Test
    void repeatedCrossingOfPathArrayEnd() {
        for (final int prefix : new int[] { 30, 31, 32, 33 }) {
            final FanOutNode[] path = new FanOutNode[prefix];
            for (int i = 0; i < prefix; i++) {
                path[i] = new FanOutNode();
                if (i > 0) {
                    path[i - 1].peers.add(path[i]);
                }
            }
            final FanOutNode last = path[prefix - 1];
            for (int c = 0; c < 4; c++) {
                final FanOutNode child = new FanOutNode();
                final FanOutNode grandchild = new FanOutNode();
                child.peers.add(grandchild);
                grandchild.peers.add(path[c * (prefix - 1) / 3]);
                grandchild.peers.add(child);
                grandchild.peers.add(last);
                last.peers.add(child);
            }
            assertEquals(expectedFanOutHash(path[0]), path[0].hashCode(), () -> "prefix " + prefix);
            assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences(), () -> "prefix " + prefix);
        }
    }

    /**
     * The self-reference contributes zero and the following element contributes its hash code exactly once.
     */
    @Test
    void selfReferentialArrayContributesTrailingElementOnce() {
        final Object[] array = { null, 1 };
        array[0] = array;
        final int expected = 17 * 37 * 37 + 1;
        assertEquals(expected, new HashCodeBuilder().append(array).toHashCode());
        assertEquals(expected, new HashCodeBuilder().append((Object) array).toHashCode());
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
    }

    @Test
    void selfReferentialArrayDoesNotOverflowStack() {
        final Object[] array = new Object[1];
        array[0] = array;
        // The nested occurrence is cut, contributing only the multiplier.
        assertEquals(17 * 37, new HashCodeBuilder(17, 37).append((Object) array).toHashCode());
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
    }

    @Test
    void selfReferentialDoesNotOverflowStack() {
        final CyclicNode self = new CyclicNode("self");
        self.peer = self;
        assertNotEquals(0, self.hashCode());
    }
}
