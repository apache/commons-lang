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

import java.io.IOException;
import java.lang.reflect.Field;
import java.net.URL;
import java.net.URLClassLoader;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.function.Function;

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
import org.openjdk.jmh.annotations.TearDown;
import org.openjdk.jmh.annotations.Warmup;

/**
 * Benchmarks {@link ClassUtils#getShortClassName(Class)} for cache hits, forced cache misses, and the uncached fallback.
 *
 * <p>
 * Compare a baseline revision from before the optimization with the updated code in separate checkouts. Copy this benchmark source unchanged into both
 * checkouts, including the baseline if it does not contain the benchmark. The cache-miss and fallback cases require a baseline containing the
 * {@link ClassValue} cache. Use the same JDK, machine, and JVM options, and record both source revisions with the results. Run the checkouts sequentially
 * to avoid interference between measurements.
 * </p>
 *
 * <p>
 * Run these POSIX shell commands from the baseline checkout, then repeat them from the updated checkout with
 * {@code benchmark_result=/tmp/classutils-class-after.json}. The GC profiler reports allocation per operation as {@code gc.alloc.rate.norm}, in bytes
 * per operation. The explicit iteration settings reproduce the fast-path comparison; omitting them uses the longer annotation defaults. Ensure that
 * Maven and {@code java} use the same JDK.
 * </p>
 *
 * <pre>
 * benchmark_result=/tmp/classutils-class-before.json
 * mvn -B -ntp -Pbenchmark clean test-compile dependency:build-classpath -Dmdep.outputFile=target/benchmark-classpath.txt
 * java -cp "target/test-classes:target/classes:$(cat target/benchmark-classpath.txt)" \
 *   org.openjdk.jmh.Main org.apache.commons.lang3.ClassUtilsGetShortClassNameClassBenchmark \
 *   -t 1 -f 3 -wi 3 -i 5 -w 500ms -r 500ms \
 *   -prof gc -jvmArgs "-Xms256m -Xmx256m" -rf json -rff "$benchmark_result"
 * </pre>
 *
 * <p>
 * {@link #getShortClassName()} measures repeated public lookups, which become cache hits after warmup on cache-enabled revisions.
 * {@link #getShortClassNameCacheMiss(CacheState)} includes both eviction and the following public lookup. Class loading and reflection metadata are
 * warm, so this does not measure JVM startup or first-ever class loading. Reflection used to access the private cache occurs only during setup.
 * Use one benchmark thread for the forced-miss case because concurrent lookups share the cache.
 * </p>
 *
 * <p>
 * {@link #getShortClassNameUncached(FallbackState)} invokes the public API through a separate class loader that rejects {@link ClassValue}, using
 * a {@link Function} adapter. This simulates the unavailable-cache path on the selected JDK; it is not an Android device benchmark. Class-loader
 * construction, reflection, and adapter creation occur only during setup.
 * </p>
 *
 * <p>
 * Use {@code -p shape=topLevel,referenceArray,primitive,primitiveArray} to focus on names without dollar signs. The member, local, anonymous, and
 * member-array shapes provide controls for the reflective path. To select only cache hits, misses, or the fallback, append
 * {@code .getShortClassName$}, {@code .getShortClassNameCacheMiss$}, or {@code .getShortClassNameUncached$} to the benchmark selector and quote it.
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
     * Provides access to the cache only for the forced-miss benchmark.
     */
    @State(Scope.Thread)
    public static class CacheState {

        /** The cache used by the public lookup. */
        private ClassValue<?> cache;

        /**
         * Locates the cache outside the measured operation.
         *
         * @throws ReflectiveOperationException if the revision does not expose the expected private cache.
         */
        @Setup
        public void setUp() throws ReflectiveOperationException {
            final Class<?> holder = Class.forName(ClassUtils.class.getName() + "$ShortClassNameCache");
            final Field cacheField = holder.getDeclaredField("CACHE");
            cacheField.setAccessible(true);
            cache = (ClassValue<?>) cacheField.get(null);
        }
    }

    /**
     * Invokes the public lookup from the isolated class loader without reflection in the measured operation.
     */
    public static final class FallbackLookup implements Function<Class<?>, String> {

        @Override
        public String apply(final Class<?> type) {
            return ClassUtils.getShortClassName(type);
        }
    }

    /**
     * Provides an isolated public lookup for the unavailable-cache benchmark.
     */
    @State(Scope.Thread)
    public static class FallbackState {

        /** The loader containing the isolated ClassUtils and adapter. */
        private NoClassValueClassLoader loader;

        /** The adapter calling the isolated public API. */
        private Function<Class<?>, String> lookup;

        /**
         * Creates the isolated lookup and verifies that the cache is unavailable.
         *
         * @throws ReflectiveOperationException if the isolated implementation or adapter cannot be initialized.
         */
        @Setup
        @SuppressWarnings("unchecked")
        public void setUp() throws ReflectiveOperationException {
            final URL[] paths = {
                ClassUtils.class.getProtectionDomain().getCodeSource().getLocation(),
                StringUtils.class.getProtectionDomain().getCodeSource().getLocation(),
                ClassUtilsGetShortClassNameClassBenchmark.class.getProtectionDomain().getCodeSource().getLocation()
            };
            loader = new NoClassValueClassLoader(paths);
            final Class<?> isolated = Class.forName(ClassUtils.class.getName(), true, loader);
            final Field available = isolated.getDeclaredField("CLASS_VALUE_AVAILABLE");
            available.setAccessible(true);
            if (available.getBoolean(null)) {
                throw new IllegalStateException("The isolated ClassUtils must not have access to ClassValue");
            }
            lookup = (Function<Class<?>, String>) Class.forName(FallbackLookup.class.getName(), true, loader).getDeclaredConstructor().newInstance();
        }

        /**
         * Closes the isolated loader after the trial.
         *
         * @throws IOException if closing the loader fails.
         */
        @TearDown
        public void tearDown() throws IOException {
            loader.close();
        }
    }

    /**
     * A member class.
     */
    static final class Member {
        // Empty.
    }

    /**
     * Loads the checkout's classes without ClassValue.
     */
    private static final class NoClassValueClassLoader extends URLClassLoader {

        /**
         * Constructs an isolated loader using the system class loader's parent.
         *
         * @param paths the production and benchmark class locations.
         */
        private NoClassValueClassLoader(final URL[] paths) {
            super(paths, ClassLoader.getSystemClassLoader().getParent());
        }

        @Override
        protected Class<?> loadClass(final String name, final boolean resolve) throws ClassNotFoundException {
            if ("java.lang.ClassValue".equals(name)) {
                throw new ClassNotFoundException(name);
            }
            return super.loadClass(name, resolve);
        }
    }

    /**
     * The class shape to measure.
     */
    @Param({ "topLevel", "member", "local", "anonymous", "array", "referenceArray", "primitive", "primitiveArray" })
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
     * Gets the short name after evicting its cache entry; eviction is included in the measured operation.
     *
     * @param state the cache to invalidate.
     * @return the newly computed short class name.
     */
    @Benchmark
    public String getShortClassNameCacheMiss(final CacheState state) {
        state.cache.remove(cls);
        return ClassUtils.getShortClassName(cls);
    }

    /**
     * Gets the short name through the public API when ClassValue is unavailable.
     *
     * @param state the isolated lookup.
     * @return the short class name.
     */
    @Benchmark
    public String getShortClassNameUncached(final FallbackState state) {
        return state.lookup.apply(cls);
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
        case "referenceArray":
            cls = String[][].class;
            break;
        case "primitive":
            cls = int.class;
            break;
        case "primitiveArray":
            cls = int[][].class;
            break;
        default:
            throw new IllegalArgumentException(shape);
        }
    }
}
