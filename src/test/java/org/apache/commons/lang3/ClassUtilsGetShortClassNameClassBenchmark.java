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
package org.apache.commons.lang3;

import java.util.Map;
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
 * Benchmarks {@link ClassUtils#getShortClassName(Class)} for repeated calls with the same class.
 *
 * <p>
 * Compare a baseline revision from before the optimization with the updated code in separate checkouts. Copy this benchmark source unchanged into both
 * checkouts, including the baseline if it does not contain the benchmark. Use the same JDK, machine, and JVM options, and record both source revisions
 * with the results. Run the checkouts sequentially to avoid interference between measurements.
 * </p>
 *
 * <p>
 * Run these POSIX shell commands from the baseline checkout, then repeat them from the updated checkout with
 * {@code benchmark_result=/tmp/classutils-class-after.json}. The GC profiler reports allocation per operation as {@code gc.alloc.rate.norm}, in bytes
 * per operation.
 * </p>
 *
 * <pre>
 * benchmark_result=/tmp/classutils-class-before.json
 * mvn -B -ntp -Pbenchmark clean test-compile dependency:build-classpath -Dmdep.outputFile=target/benchmark-classpath.txt
 * java -cp "target/test-classes:target/classes:$(cat target/benchmark-classpath.txt)" \
 *   org.openjdk.jmh.Main org.apache.commons.lang3.ClassUtilsGetShortClassNameClassBenchmark \
 *   -prof gc -jvmArgs "-Xms256m -Xmx256m" -rf json -rff "$benchmark_result"
 * </pre>
 *
 * <p>
 * The shapes differ in how much reflective work the uncached name computation does: it takes one step for the class itself and one for each
 * declaring class, and local and anonymous classes stop the walk at their first step and use the binary name.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(3)
@Warmup(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 1, timeUnit = TimeUnit.SECONDS)
public class ClassUtilsGetShortClassNameClassBenchmark {

    /**
     * A member class.
     */
    static final class Member {
        // Empty.
    }

    /**
     * The class shape to measure.
     */
    @Param({ "topLevel", "member", "local", "anonymous", "array" })
    public String shape;

    private Class<?> cls;

    /**
     * Constructs a benchmark state.
     */
    public ClassUtilsGetShortClassNameClassBenchmark() {
        // Empty.
    }

    /**
     * Gets the short class name of the prepared class.
     *
     * @return the short class name.
     */
    @Benchmark
    public String getShortClassName() {
        return ClassUtils.getShortClassName(cls);
    }

    /**
     * Prepares the class for the current shape.
     */
    @Setup
    public void setUp() {
        final class Local {
            // Empty.
        }
        switch (shape) {
        case "topLevel":
            cls = String.class;
            break;
        case "member":
            cls = Map.Entry.class;
            break;
        case "local":
            cls = Local.class;
            break;
        case "anonymous":
            cls = new Object() {
                // Empty.
            }.getClass();
            break;
        case "array":
            cls = Member[][].class;
            break;
        default:
            throw new IllegalArgumentException(shape);
        }
    }
}
