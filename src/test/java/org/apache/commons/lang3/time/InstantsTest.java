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

import static org.apache.commons.lang3.time.TimeTestFixtures.BEFORE_EPOCH;
import static org.apache.commons.lang3.time.TimeTestFixtures.FIXED_END;
import static org.apache.commons.lang3.time.TimeTestFixtures.withClock;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;

import java.time.Duration;
import java.time.Instant;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests {@link Instants}.
 */
class InstantsTest extends AbstractLangTest {

    /**
     * An Instant far in the future whose epoch-millis overflow {@code long}: seconds chosen so that {@code seconds * 1_000} exceeds {@link Long#MAX_VALUE}.
     */
    private static final Instant INSTANT_FAR_FUTURE = Instant.ofEpochSecond(Long.MAX_VALUE / 1_000 + 1_000);
    /**
     * An Instant far in the past whose epoch-millis underflow {@code long}: seconds chosen so that {@code seconds * 1_000} is less than {@link Long#MIN_VALUE}.
     */
    private static final Instant INSTANT_FAR_PAST = Instant.ofEpochSecond(Long.MIN_VALUE / 1_000 - 1_000);

    /**
     * Gets inputs that represent the epoch.
     *
     * @return {@link Instant#EPOCH} and null.
     */
    static Stream<Instant> epochInstants() {
        return Stream.of(Instant.EPOCH, null);
    }

    /**
     * Gets non-null instants for testing both overloads of {@link Instants#toInstant(Instant)}.
     *
     * @return Instants before, at, and after the epoch.
     */
    static Stream<Instant> instants() {
        return Stream.of(Instant.MIN, BEFORE_EPOCH, Instant.EPOCH, Instant.ofEpochMilli(1_000), FIXED_END, Instant.MAX);
    }

    @ParameterizedTest
    @MethodSource("epochInstants")
    void testToEpochMillisEpoch(final Instant instant) {
        assertEquals(0L, Instants.toEpochMillis(instant));
    }

    @Test
    void testToEpochMillisFractional() {
        assertEquals(-877L, Instants.toEpochMillis(BEFORE_EPOCH));
        assertEquals(FIXED_END.toEpochMilli(), Instants.toEpochMillis(FIXED_END));
    }

    @Test
    void testToEpochMillisOverflowReturnsMaxValue() {
        assertEquals(Long.MAX_VALUE, Instants.toEpochMillis(INSTANT_FAR_FUTURE));
    }

    @ParameterizedTest
    @ValueSource(longs = { Long.MIN_VALUE, -1_000_000, 1_000_000, Long.MAX_VALUE })
    void testToEpochMillisRoundTrip(final long millis) {
        assertEquals(millis, Instants.toEpochMillis(Instant.ofEpochMilli(millis)));
    }

    @Test
    void testToEpochMillisUnderflowReturnsMinValue() {
        assertEquals(Long.MIN_VALUE, Instants.toEpochMillis(INSTANT_FAR_PAST));
    }

    @ParameterizedTest
    @MethodSource("instants")
    void testToInstantNonNullReturnsSameInstance(final Instant instant) {
        assertSame(instant, Instants.toInstant(instant));
        assertSame(instant, Instants.toInstant(instant, Instant.ofEpochMilli(9_999)));
        assertSame(instant, Instants.toInstant(instant, null));
    }

    @Test
    void testToInstantNullReturnsEpoch() {
        assertEquals(Instant.EPOCH, Instants.toInstant(null));
    }

    @ParameterizedTest
    @NullSource
    @MethodSource("instants")
    void testToInstantWithDefaultNullReturnsDefault(final Instant defaultInstant) {
        assertSame(defaultInstant, Instants.toInstant(null, defaultInstant));
    }

    /**
     * Tests exact millisecond differences, including a start equal to the end.
     *
     * @param millis The expected signed duration in milliseconds.
     */
    @ParameterizedTest
    @ValueSource(longs = { -1_000, -1, 0, 1, 1_000 })
    void testToMillisSince(final long millis) {
        final Instant start = FIXED_END.minusMillis(millis);
        withClock(FIXED_END, now -> assertEquals(millis, Instants.toMillisSince(start)));
    }

    /**
     * Tests that a one-nanosecond interval crossing a millisecond boundary still measures zero whole milliseconds.
     *
     * @param endMillis The boundary in milliseconds since the epoch.
     */
    @ParameterizedTest
    @ValueSource(longs = { -1, 0, 1 })
    void testToMillisSinceAcrossMillisecondBoundary(final long endMillis) {
        final Instant end = Instant.ofEpochMilli(endMillis);
        final Instant start = end.minusNanos(1);
        withClock(end, now -> assertEquals(0L, Instants.toMillisSince(start)));
    }

    @Test
    void testToMillisSinceClockChange() {
        final Instant start = FIXED_END.plusMillis(1_000);
        withClock(FIXED_END, now -> {
            assertEquals(-1_000L, Instants.toMillisSince(start));
            now.set(start.plusMillis(1));
            assertEquals(1L, Instants.toMillisSince(start));
        });
    }

    @ParameterizedTest
    @MethodSource("epochInstants")
    void testToMillisSinceEpoch(final Instant start) {
        withClock(FIXED_END, now -> {
            assertEquals(FIXED_END.toEpochMilli(), Instants.toMillisSince(start));
            now.set(Instant.EPOCH);
            assertEquals(0L, Instants.toMillisSince(start));
        });
    }

    @Test
    void testToMillisSinceFutureInstantIsNegative() {
        // Align both instants to whole milliseconds so no fractional milliseconds need rounding.
        final long endMillis = FIXED_END.toEpochMilli();
        final Instant future = Instant.ofEpochMilli(Long.MAX_VALUE);
        withClock(Instant.ofEpochMilli(endMillis), now -> {
            assertEquals(endMillis - Long.MAX_VALUE, Instants.toMillisSince(future));
            now.set(future);
            assertEquals(Long.MAX_VALUE, Instants.toMillisSince(Instant.EPOCH));
        });
    }

    /**
     * {@link Instant#MAX} is in the future, so the duration from it to now is negative and underflows {@code long}
     * millis; the bound is {@link Long#MIN_VALUE}.
     */
    @Test
    void testToMillisSinceInstantMaxUnderflowReturnsMinValue() {
        assertEquals(Long.MIN_VALUE, Instants.toMillisSince(Instant.MAX));
    }

    /**
     * {@link Instant#MIN} is in the past, so the duration from it to now is positive and overflows {@code long}
     * millis; the bound is {@link Long#MAX_VALUE}.
     */
    @Test
    void testToMillisSinceInstantMinOverflowReturnsMaxValue() {
        assertEquals(Long.MAX_VALUE, Instants.toMillisSince(Instant.MIN));
    }

    /**
     * Tests negative fractional milliseconds using the running JDK's rounding behavior for {@link Duration#toMillis()}.
     *
     * @param nanos The negative elapsed time in nanoseconds.
     */
    @ParameterizedTest
    @ValueSource(longs = { -1_000_000_001, -999_999_999, -1_000_001, -999_999, -1 })
    void testToMillisSinceNegativeFractionalMillis(final long nanos) {
        final Instant start = FIXED_END.minusNanos(nanos);
        final long expected = Duration.ofNanos(nanos).toMillis();
        withClock(FIXED_END, now -> assertEquals(expected, Instants.toMillisSince(start)));
    }
}
