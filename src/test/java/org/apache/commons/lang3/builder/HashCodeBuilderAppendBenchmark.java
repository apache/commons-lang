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
 * Measures {@link HashCodeBuilder#append(Object)} cycle detection on object paths of different depths.
 *
 * <p>
 * Each node's {@code hashCode()} appends its label and its successor, so hashing the head of an {@code n}-node chain nests {@code append(Object)} {@code n}
 * levels deep. The depths cover paths that stay within the per-thread path array, paths that just cross its end, and long paths. The ring variant closes
 * the chain back to its head, so the last level detects a cycle.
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
public class HashCodeBuilderAppendBenchmark {

    /**
     * A node whose hash code appends its label and its successor.
     */
    private static final class Node {
        private final int label;
        private Node next;

        Node(final int label) {
            this.label = label;
        }

        @Override
        public boolean equals(final Object obj) {
            return this == obj;
        }

        @Override
        public int hashCode() {
            return new HashCodeBuilder(17, 37).append(label).append(next).toHashCode();
        }
    }

    /**
     * The number of nodes, and so the {@code append(Object)} nesting depth.
     */
    @Param({ "1", "10", "32", "33", "100", "1000" })
    public int depth;

    private Node chain;
    private Node ring;

    private static Node build(final int depth, final boolean closed) {
        final Node head = new Node(0);
        Node tail = head;
        for (int i = 1; i < depth; i++) {
            tail.next = new Node(i);
            tail = tail.next;
        }
        if (closed) {
            tail.next = head;
        }
        return head;
    }

    /**
     * Measures hashing an acyclic chain.
     *
     * @return the hash code.
     */
    @Benchmark
    public int chain() {
        return chain.hashCode();
    }

    /**
     * Measures hashing a chain whose last node points back to its head.
     *
     * @return the hash code.
     */
    @Benchmark
    public int ring() {
        return ring.hashCode();
    }

    /**
     * Prepares the chains outside the measured operations.
     */
    @Setup
    public void setup() {
        chain = build(depth, false);
        ring = build(depth, true);
    }
}
