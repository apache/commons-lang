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

import java.util.concurrent.TimeUnit;

import org.openjdk.jmh.annotations.Benchmark;
import org.openjdk.jmh.annotations.BenchmarkMode;
import org.openjdk.jmh.annotations.Fork;
import org.openjdk.jmh.annotations.Measurement;
import org.openjdk.jmh.annotations.Mode;
import org.openjdk.jmh.annotations.OutputTimeUnit;
import org.openjdk.jmh.annotations.Param;
import org.openjdk.jmh.annotations.Scope;
import org.openjdk.jmh.annotations.Setup;
import org.openjdk.jmh.annotations.State;
import org.openjdk.jmh.annotations.Warmup;

/**
 * Measures the pair cycle detection of {@link EqualsBuilder} and {@link CompareToBuilder} on object paths of different depths.
 *
 * <p>
 * Each benchmark compares two equal, separately built structures {@code n} levels deep: nested {@code Object[]} arrays for
 * {@link EqualsBuilder#append(Object[], Object[])}, node chains whose {@code compareTo} appends the successors for
 * {@link CompareToBuilder#append(Object, Object)}, and node chains whose {@code equals} uses {@link EqualsBuilder#reflectionEquals(Object, Object, boolean)}.
 * The depths cover paths that stay within the per-thread path array, paths that just cross its end, and long paths.
 * </p>
 *
 * <p>
 * Run unchanged benchmark sources against the baseline and updated library in separate JVMs on the same JDK, with the same options. Compile with
 * {@code mvn -B -ntp -Pbenchmark test-compile}, then run {@code org.openjdk.jmh.Main} with this class's name on the test class path.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(3)
@Warmup(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
public class PairBuilderAppendBenchmark {

    /**
     * A node whose {@code compareTo} appends its label and its successor, and whose {@code equals} compares its fields by reflection.
     */
    public static final class Node implements Comparable<Node> {
        private final int label;
        private Node next;

        Node(final int label) {
            this.label = label;
        }

        @Override
        public int compareTo(final Node o) {
            return new CompareToBuilder().append(label, o.label).append(next, o.next).toComparison();
        }

        @Override
        public boolean equals(final Object obj) {
            return EqualsBuilder.reflectionEquals(this, obj, false);
        }

        @Override
        public int hashCode() {
            return label;
        }
    }

    private static Object[] arrays(final int depth) {
        final Object[] head = new Object[2];
        Object[] tail = head;
        for (int i = 1; i < depth; i++) {
            final Object[] next = new Object[2];
            tail[0] = Integer.valueOf(i);
            tail[1] = next;
            tail = next;
        }
        return head;
    }

    private static Node chain(final int depth) {
        final Node head = new Node(0);
        Node tail = head;
        for (int i = 1; i < depth; i++) {
            tail.next = new Node(i);
            tail = tail.next;
        }
        return head;
    }

    /**
     * The nesting depth.
     */
    @Param({ "1", "10", "32", "33", "100" })
    public int depth;

    private Object[] leftArrays;
    private Object[] rightArrays;
    private Node leftChain;
    private Node rightChain;

    /**
     * Measures {@link CompareToBuilder#append(Object, Object)} on two equal chains.
     *
     * @return the comparison.
     */
    @Benchmark
    public int compareTo() {
        return leftChain.compareTo(rightChain);
    }

    /**
     * Measures {@link EqualsBuilder#append(Object[], Object[])} on two equal nested arrays.
     *
     * @return whether the arrays are equal.
     */
    @Benchmark
    public boolean equalsArrays() {
        return new EqualsBuilder().append(leftArrays, rightArrays).isEquals();
    }

    /**
     * Measures {@link EqualsBuilder#reflectionEquals(Object, Object, boolean)} on two equal chains.
     *
     * @return whether the chains are equal.
     */
    @Benchmark
    public boolean reflectionEquals() {
        return leftChain.equals(rightChain);
    }

    /**
     * Prepares the structures outside the measured operations.
     */
    @Setup
    public void setup() {
        leftArrays = arrays(depth);
        rightArrays = arrays(depth);
        leftChain = chain(depth);
        rightChain = chain(depth);
    }
}
