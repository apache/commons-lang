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
package org.apache.commons.lang3.concurrent;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;

/**
 * Tests {@link MultiBackgroundInitializer#close()}.
 */
class MultiBackgroundInitializerCloseTest extends AbstractLangTest {

    private static BackgroundInitializer<String> failingChild(final ConcurrentException failure) {
        return new BackgroundInitializer<String>() {
            @Override
            public void close() throws ConcurrentException {
                throw failure;
            }
        };
    }

    private static BackgroundInitializer<String> failingCloser(final IOException failure) {
        return BackgroundInitializer.<String>builder().setInitializer(() -> "value").setCloser(value -> {
            throw failure;
        }).get();
    }

    @Test
    void testCloseCauseTakesPrecedenceAndStopsAfterOneLevel() {
        final IOException cause = new IOException("cause");
        final ConcurrentException failure = new ConcurrentException(cause);
        cause.initCause(failure);
        failure.addSuppressed(new IOException("secondary"));
        final MultiBackgroundInitializer root = new MultiBackgroundInitializer();
        root.addInitializer("child", failingChild(failure));
        final ConcurrentException thrown = assertThrows(ConcurrentException.class, root::close);
        assertArrayEquals(new Throwable[] { cause }, thrown.getSuppressed());
        assertSame(failure, cause.getCause());
    }

    @Test
    void testCloseContinuesAfterFirstFailureRegardlessOfIterationOrder() {
        final MultiBackgroundInitializer root = new MultiBackgroundInitializer();
        final ConcurrentException failure = new ConcurrentException("first close");
        final AtomicInteger attempts = new AtomicInteger();
        // Whichever child runs first fails. The remaining child must still be closed.
        for (int i = 0; i < 2; i++) {
            root.addInitializer("child" + i, new BackgroundInitializer<String>() {
                @Override
                public void close() throws ConcurrentException {
                    if (attempts.incrementAndGet() == 1) {
                        throw failure;
                    }
                }
            });
        }
        final ConcurrentException thrown = assertThrows(ConcurrentException.class, root::close);
        assertEquals(2, attempts.get());
        assertArrayEquals(new Throwable[] { failure }, thrown.getSuppressed());
    }

    @Test
    void testCloseCyclicSuppressedExceptions() {
        final ConcurrentException first = new ConcurrentException("first");
        final ConcurrentException second = new ConcurrentException("second");
        first.addSuppressed(second);
        second.addSuppressed(first);
        final MultiBackgroundInitializer root = new MultiBackgroundInitializer();
        root.addInitializer("child", failingChild(first));
        final ConcurrentException thrown = assertThrows(ConcurrentException.class, root::close);
        assertArrayEquals(new Throwable[] { second }, thrown.getSuppressed());
        assertSame(first, second.getSuppressed()[0]);
    }

    @Test
    void testCloseMultipleNestedFailuresAndSiblings() throws ConcurrentException {
        final IOException first = new IOException("first");
        final IOException second = new IOException("second");
        final IOException third = new IOException("third");
        final MultiBackgroundInitializer inner = new MultiBackgroundInitializer();
        inner.addInitializer("first", failingCloser(first));
        inner.addInitializer("second", failingCloser(second));
        final MultiBackgroundInitializer middle = new MultiBackgroundInitializer();
        middle.addInitializer("inner", inner);
        final MultiBackgroundInitializer sibling = new MultiBackgroundInitializer();
        sibling.addInitializer("third", failingCloser(third));
        final AtomicInteger closed = new AtomicInteger();
        final MultiBackgroundInitializer root = new MultiBackgroundInitializer();
        root.addInitializer("middle", middle);
        root.addInitializer("sibling", sibling);
        root.addInitializer("successful", BackgroundInitializer.<String>builder()
                .setInitializer(() -> "value").setCloser(value -> closed.incrementAndGet()).get());
        root.start();
        assertTrue(root.get().isSuccessful());
        final ConcurrentException thrown = assertThrows(ConcurrentException.class, root::close);
        assertEquals(1, closed.get());
        final List<Throwable> failures = Arrays.asList(thrown.getSuppressed());
        assertEquals(3, failures.size());
        assertTrue(failures.containsAll(Arrays.asList(first, second, third)));
    }

    @Test
    void testCloseWithoutCauseOrSuppressedExceptions() {
        final ConcurrentException first = new ConcurrentException("first");
        final ConcurrentException second = new ConcurrentException("second");
        final MultiBackgroundInitializer root = new MultiBackgroundInitializer();
        root.addInitializer("first", failingChild(first));
        root.addInitializer("second", failingChild(second));
        final ConcurrentException thrown = assertThrows(ConcurrentException.class, root::close);
        final List<Throwable> failures = Arrays.asList(thrown.getSuppressed());
        assertEquals(2, failures.size());
        assertTrue(failures.containsAll(Arrays.asList(first, second)));
    }
}
