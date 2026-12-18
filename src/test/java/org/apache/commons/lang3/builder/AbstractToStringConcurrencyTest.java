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

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedList;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.concurrent.UncheckedFuture;
import org.junit.jupiter.api.Test;

/**
 * Runs two workers against the same list to exercise the {@link ToStringStyle} registry.
 *
 * @see <a href="https://issues.apache.org/jira/browse/LANG-762">LANG-762</a>
 */
abstract class AbstractToStringConcurrencyTest extends AbstractLangTest {

    /**
     * Holds the list shared by both workers in a single test.
     */
    static final class CollectionHolder {
        final List<Integer> collection;

        /**
         * Wraps the list for explicit and reflective rendering.
         *
         * @param collection the list shared by both workers.
         */
        private CollectionHolder(final List<Integer> collection) {
            this.collection = collection;
        }
    }

    /**
     * Each test copies these values into a fresh list.
     */
    private static final List<Integer> DATA = IntStream.range(0, 100_000).boxed().collect(Collectors.toList());

    /**
     * Number of strings each rendering task builds.
     */
    private static final int REPEAT = 100;

    /**
     * Creates a task that checks registry cleanup on the worker thread after each rendering.
     *
     * @param renderer builds the string for the shared holder.
     * @return the rendering task.
     */
    static Runnable renderTask(final Supplier<String> renderer) {
        return () -> {
            for (int i = 0; i < REPEAT; i++) {
                assertNotNull(renderer.get());
                assertTrue(ToStringStyle.getRegistry().isEmpty(), "The worker registry must be empty after each build");
            }
        };
    }

    /**
     * Runs both tasks in a two-thread pool and propagates worker failures to the test.
     *
     * @param first the first task.
     * @param second the second task.
     * @throws InterruptedException if interrupted while waiting for the workers.
     */
    static void runConcurrently(final Runnable first, final Runnable second) throws InterruptedException {
        final ExecutorService threadPool = Executors.newFixedThreadPool(2);
        try {
            final List<Future<Object>> futures = threadPool.invokeAll(Arrays.asList(Executors.callable(first), Executors.callable(second)));
            UncheckedFuture.on(futures).forEach(UncheckedFuture::get);
        } finally {
            threadPool.shutdown();
            assertTrue(threadPool.awaitTermination(10, TimeUnit.SECONDS), "Worker threads did not terminate");
        }
    }

    @Test
    void testArrayList() throws InterruptedException {
        testConcurrency(new CollectionHolder(new ArrayList<>(DATA)));
    }

    /**
     * Exercises concurrent access to the given holder.
     *
     * @param holder the holder shared by both workers.
     * @throws InterruptedException if interrupted while waiting for the workers.
     */
    abstract void testConcurrency(CollectionHolder holder) throws InterruptedException;

    @Test
    void testCopyOnWriteArrayList() throws InterruptedException {
        testConcurrency(new CollectionHolder(new CopyOnWriteArrayList<>(DATA)));
    }

    @Test
    void testLinkedList() throws InterruptedException {
        testConcurrency(new CollectionHolder(new LinkedList<>(DATA)));
    }
}
