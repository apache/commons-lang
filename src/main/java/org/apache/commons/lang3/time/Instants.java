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

import java.time.Instant;

/**
 * Works with {@link Instant}s.
 *
 * @since 3.21.0
 */
public class Instants {

    private static long toBound(final Instant instant, final long negBound, final long posBound) {
        return instant.getEpochSecond() < 0 ? negBound : posBound;
    }

    /**
     * Converts an instant to milliseconds since the epoch, clamping overflow to the limits of a {@code long}.
     *
     * @param instant The instant to convert, or null for {@link Instant#EPOCH}.
     * @return The epoch milliseconds.
     * @see Instant#toEpochMilli()
     * @see Long#MIN_VALUE
     * @see Long#MAX_VALUE
     */
    public static long toEpochMillis(final Instant instant) {
        final Instant instant2 = toInstant(instant);
        try {
            return instant2.toEpochMilli();
        } catch (final ArithmeticException e) {
            return toBound(instant2, Long.MIN_VALUE, Long.MAX_VALUE);
        }
    }

    /**
     * Returns the given non-null instant, or {@link Instant#EPOCH} if null.
     *
     * @param instant The instant to test, may be null.
     * @return The given non-null instant, or {@link Instant#EPOCH} if null.
     */
    public static Instant toInstant(final Instant instant) {
        return toInstant(instant, Instant.EPOCH);
    }

    /**
     * Returns the given non-null instant, or {@code defaultInstant} if instant is null.
     *
     * @param instant The instant to test, may be null.
     * @param defaultInstant The default instant to use if the given instant is null, may be null.
     * @return The given non-null instant, or {@code defaultInstant} if null.
     */
    public static Instant toInstant(final Instant instant, final Instant defaultInstant) {
        return instant != null ? instant : defaultInstant;
    }

    /**
     * Computes the milliseconds from the given instant to the current instant, clamping overflow to the limits of a {@code long}.
     *
     * @param instant The start instant, or null for {@link Instant#EPOCH}.
     * @return The elapsed milliseconds, which may be negative for a future instant.
     */
    public static long toMillisSince(final Instant instant) {
        return DurationUtils.toMillisLong(DurationUtils.since(toInstant(instant)));
    }

    /**
     * No instances needed.
     */
    private Instants() {
        // empty.
    }
}
