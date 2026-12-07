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
 * Measures ordinary builder usage and reflective operations with different field counts.
 *
 * <p>
 * Run unchanged benchmark sources against the baseline and updated library in separate JVMs on the same JDK, with the same options and system properties.
 * Run the revisions sequentially and compare both time and allocation, for example with JMH's {@code -prof gc} option. Use the default accessibility
 * property so that reflection includes private fields. The non-final state inputs prevent constant folding of the ordinary builder results.
 * </p>
 *
 * <p>
 * Compile with {@code mvn -B -ntp -Pbenchmark test-compile}, then run {@code org.openjdk.jmh.Main} with this class's name on the test class path.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(3)
@Warmup(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
public class AbstractReflectionBenchmark {

    /**
     * Adds fourteen fields to exercise a larger object and inherited fields.
     */
    private static final class LargeSample extends SmallSample {
        private final int c;
        private final int d;
        private final int e;
        private final int f;
        private final int g;
        private final int h;
        private final int i;
        private final int j;
        private final int k;
        private final int l;
        private final int m;
        private final int n;
        private final int o;
        private final int p;

        LargeSample(final int value) {
            super(value);
            c = value + 2;
            d = value + 3;
            e = value + 4;
            f = value + 5;
            g = value + 6;
            h = value + 7;
            i = value + 8;
            j = value + 9;
            k = value + 10;
            l = value + 11;
            m = value + 12;
            n = value + 13;
            o = value + 14;
            p = value + 15;
        }
    }

    /**
     * Supplies equal but distinct objects, requiring reflection to visit every field.
     */
    @State(Scope.Thread)
    public static class ReflectionState {
        /**
         * The number of fields to visit.
         */
        @Param({ "2", "16" })
        public int fieldCount;

        private Object left;
        private Object right;

        /**
         * Prepares the reflection inputs outside the measured operations.
         */
        @Setup
        public void setup() {
            left = fieldCount == 2 ? new SmallSample(42) : new LargeSample(42);
            right = fieldCount == 2 ? new SmallSample(42) : new LargeSample(42);
        }
    }

    /**
     * Supplies two private fields for a small reflective operation.
     */
    private static class SmallSample {
        private final int a;
        private final int b;

        SmallSample(final int value) {
            a = value;
            b = value + 1;
        }
    }

    private int leftInt = 42;
    private int rightInt = 42;
    private long leftLong = 43L;
    private long rightLong = 43L;
    private String text = "value";
    private String secondText = "second value";
    private String thirdText = "third value";
    private Object object = new Object();

    /**
     * Measures ordinary comparison building.
     *
     * @return the comparison result.
     */
    @Benchmark
    public int compareToBuilder() {
        return new CompareToBuilder().append(leftInt, rightInt).append(leftLong, rightLong).toComparison();
    }

    /**
     * Measures ordinary equality building with independent operands.
     *
     * @return the equality result.
     */
    @Benchmark
    public boolean equalsBuilder() {
        return new EqualsBuilder().append(leftInt, rightInt).append(leftLong, rightLong).isEquals();
    }

    /**
     * Measures hash code building with the default constructor and an object field.
     *
     * @return the hash code.
     */
    @Benchmark
    public int hashCodeBuilderDefault() {
        return new HashCodeBuilder().append(text).append(leftInt).append(leftLong).toHashCode();
    }

    /**
     * Measures ordinary hash code building with three non-null object fields and primitive fields.
     *
     * @return the hash code.
     */
    @Benchmark
    public int hashCodeBuilderObjectFields() {
        return new HashCodeBuilder().append(text).append(secondText).append(thirdText).append(leftInt).append(leftLong).toHashCode();
    }

    /**
     * Measures hash code building with explicit odd numbers and primitive fields.
     *
     * @return the hash code.
     */
    @Benchmark
    public int hashCodeBuilderPrimitives() {
        return new HashCodeBuilder(17, 37).append(leftInt).append(leftLong).toHashCode();
    }

    /**
     * Measures reflective diff building across all fields.
     *
     * @param state the reflection inputs.
     * @return the diff result.
     */
    @Benchmark
    public DiffResult<Object> reflectionDiff(final ReflectionState state) {
        return ReflectionDiffBuilder.builder().setDiffBuilder(DiffBuilder.builder().setLeft(state.left).setRight(state.right).build()).get().build();
    }

    /**
     * Measures reflective equality across all fields.
     *
     * @param state the reflection inputs.
     * @return the equality result.
     */
    @Benchmark
    public boolean reflectionEquals(final ReflectionState state) {
        return EqualsBuilder.reflectionEquals(state.left, state.right);
    }

    /**
     * Measures reflective string building across all fields.
     *
     * @param state the reflection inputs.
     * @return the string representation.
     */
    @Benchmark
    public String reflectionToString(final ReflectionState state) {
        return ReflectionToStringBuilder.toString(state.left, ToStringStyle.NO_CLASS_NAME_STYLE);
    }

    /**
     * Measures ordinary string building.
     *
     * @return the string representation.
     */
    @Benchmark
    public String toStringBuilder() {
        return new ToStringBuilder(object, ToStringStyle.NO_CLASS_NAME_STYLE).append("value", leftInt).toString();
    }
}
