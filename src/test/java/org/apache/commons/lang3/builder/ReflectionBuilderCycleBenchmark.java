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
 * Measures cycle guards on equal, independently built chains for reflective hashing and diffing.
 *
 * <p>
 * Diff field equality recursively invokes reflection diff with its initial equality shortcut disabled, so the diff guard reaches every level of the chain.
 * Compare identical benchmark sources against the baseline and updated library in separate JVMs, including allocation measurements.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(3)
@Warmup(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
public class ReflectionBuilderCycleBenchmark {
    /**
     * A node whose hash and equality operations use the reflection builders.
     */
    public static final class Node {
        private final int label;
        private Node next;

        Node(final int label) {
            this.label = label;
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }

        @Override
        public boolean equals(final Object other) {
            return other instanceof Node && diff((Node) other).getNumberOfDiffs() == 0;
        }

        /**
         * Compares the node fields while allowing their equality checks to re-enter the diff guard.
         *
         * @param other the other node.
         * @return the differences.
         */
        DiffResult<Node> diff(final Node other) {
            return ReflectionDiffBuilder.<Node>builder().setDiffBuilder(DiffBuilder.<Node>builder()
                    .setLeft(this).setRight(other).setTestObjectsEquals(false).build()).build().build();
        }
    }

    /**
     * The number of nodes in each chain.
     */
    @Param({ "1", "10", "32", "33", "100" })
    public int depth;

    private Node left;
    private Node right;

    /**
     * Creates an acyclic chain.
     *
     * @return its head.
     */
    private Node chain() {
        Node result = null;
        for (int i = depth - 1; i >= 0; i--) {
            final Node next = new Node(i);
            next.next = result;
            result = next;
        }
        return result;
    }

    /**
     * Prepares both chains outside measured operations.
     */
    @Setup
    public void setup() {
        left = chain();
        right = chain();
    }

    /**
     * Measures reflective hashing over the chain.
     *
     * @return the hash code.
     */
    @Benchmark
    public int reflectionHashCode() {
        return left.hashCode();
    }

    /**
     * Measures recursive reflective diffing over both chains.
     *
     * @return the number of differences.
     */
    @Benchmark
    public int reflectionDiff() {
        return left.diff(right).getNumberOfDiffs();
    }
}
