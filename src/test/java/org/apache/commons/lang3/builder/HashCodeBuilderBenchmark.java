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
import org.openjdk.jmh.annotations.Scope;
import org.openjdk.jmh.annotations.State;
import org.openjdk.jmh.annotations.Warmup;

/**
 * Measures the cost of the common {@code new XBuilder(...).append(...).build()} idiom used in {@code hashCode()} and {@code equals()} implementations.
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(1)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
public class HashCodeBuilderBenchmark {

    private final String s = "value";
    private final int i = 42;
    private final long l = 42L;

    @Benchmark
    public boolean equalsBuilder() {
        return new EqualsBuilder().append(s, "value").append(i, 42).append(l, 42L).isEquals();
    }

    @Benchmark
    public int hashCodeBuilderDefault() {
        return new HashCodeBuilder().append(s).append(i).append(l).toHashCode();
    }

    @Benchmark
    public int hashCodeBuilderAppendObjectOnly() {
        return new HashCodeBuilder(17, 37).append(s).append(s).append(s).toHashCode();
    }

    @Benchmark
    public int hashCodeBuilderAppendPrimitivesOnly() {
        return new HashCodeBuilder(17, 37).append(i).append(l).append(true).toHashCode();
    }

    @Benchmark
    public int hashCodeBuilderOddNumbers() {
        return new HashCodeBuilder(17, 37).append(s).append(i).append(l).toHashCode();
    }
}
