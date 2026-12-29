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

import java.util.concurrent.atomic.AtomicLong;

/**
 * A simple implementation of the <a
 * href="https://martinfowler.com/bliki/CircuitBreaker.html">Circuit Breaker</a> pattern
 * that opens if the accumulated value exceeds a given threshold.
 *
 * <p>
 * The internal counter starts at zero. Each valid increment adds to the counter.
 * If the threshold is zero, any valid increment, including zero, opens the circuit breaker.
 * </p>
 *
 * <p>
 * An example of use case could be a memory circuit breaker.
 * </p>
 *
 * <pre>
 * long threshold = 10L;
 * ThresholdCircuitBreaker breaker = new ThresholdCircuitBreaker(10L);
 * ...
 * public void handleRequest(Request request) {
 *     long memoryUsed = estimateMemoryUsage(request);
 *     if (breaker.incrementAndCheckState(memoryUsed)) {
 *         // actually handle this request
 *     } else {
 *         // do something else, for example, send an error code
 *     }
 * }
 * </pre>
 *
 * <p>
 * #Thread safe#
 * </p>
 *
 * @since 3.5
 */
public class ThresholdCircuitBreaker extends AbstractCircuitBreaker<Long> {

    /**
     * The initial value of the internal counter.
     */
    private static final long INITIAL_COUNT = 0L;

    /**
     * The threshold.
     */
    private final long threshold;

    /**
     * Controls the amount used.
     */
    private final AtomicLong used;

    /**
     * Creates a new instance of {@link ThresholdCircuitBreaker} and initializes the threshold.
     *
     * @param threshold The threshold.
     */
    public ThresholdCircuitBreaker(final long threshold) {
        this.used = new AtomicLong(INITIAL_COUNT);
        this.threshold = threshold;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public boolean checkState() {
        return !isOpen();
    }

    /**
     * {@inheritDoc}
     *
     * <p>
     * Resets the internal counter back to its initial value (zero).
     * </p>
     */
    @Override
    public void close() {
        super.close();
        this.used.set(INITIAL_COUNT);
    }

    /**
     * Gets the threshold.
     *
     * @return The threshold
     */
    public long getThreshold() {
        return threshold;
    }

    /**
     * {@inheritDoc}
     *
     * <p>
     * If the threshold is zero, any valid increment, including zero, opens the circuit breaker.
     * </p>
     * <p>
     * Reaching a positive threshold exactly does not open the circuit breaker.
     * If the sum would exceed {@link Long#MAX_VALUE}, the counter saturates at {@link Long#MAX_VALUE} and the circuit breaker opens.
     * </p>
     * <p>
     * Rejected increments leave the counter and circuit breaker state unchanged.
     * </p>
     *
     * @throws IllegalArgumentException Thrown if the increment is negative.
     * @throws NullPointerException Thrown if the increment is null.
     */
    @Override
    public boolean incrementAndCheckState(final Long increment) {
        final long delta = increment.longValue();
        if (delta < 0) {
            throw new IllegalArgumentException("Increment must not be negative: " + delta);
        }
        if (threshold == 0) {
            open();
        }
        final long previous = used.getAndAccumulate(delta, (current, add) -> {
            final long next = current + add;
            // Both operands are non-negative, so overflow shows up as a decrease: saturate.
            return next < current ? Long.MAX_VALUE : next;
        });
        if (previous > threshold || delta > threshold - previous) {
            open();
        }
        return checkState();
    }

}
