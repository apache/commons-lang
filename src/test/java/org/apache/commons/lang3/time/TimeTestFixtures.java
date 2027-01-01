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

package org.apache.commons.lang3.time;

import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mockStatic;

import java.time.Instant;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

import org.mockito.MockedStatic;

/**
 * Clock and instant fixtures shared by the duration and instant tests.
 */
final class TimeTestFixtures {

    /**
     * A fractional second before the epoch.
     */
    static final Instant BEFORE_EPOCH = Instant.parse("1969-12-31T23:59:59.123456789Z");

    /**
     * A fixed end with sub-millisecond precision.
     */
    static final Instant FIXED_END = Instant.parse("2025-01-01T00:00:00.456789123Z");

    /**
     * Runs a test with a controllable {@link Instant#now()} on the current thread. Other static methods of {@link Instant} retain their usual behavior.
     *
     * @param initial The instant to return initially.
     * @param test The test, which can change the current instant during a callback.
     */
    static void withClock(final Instant initial, final Consumer<AtomicReference<Instant>> test) {
        final AtomicReference<Instant> now = new AtomicReference<>(initial);
        try (MockedStatic<Instant> instants = mockStatic(Instant.class, CALLS_REAL_METHODS)) {
            instants.when(Instant::now).thenAnswer(invocation -> now.get());
            test.accept(now);
        }
    }

    private TimeTestFixtures() {
        // No instances.
    }
}
