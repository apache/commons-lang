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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.ByteArrayInputStream;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests which failures {@link ReflectionDiffBuilder} propagates when processing fields.
 */
class ReflectionDiffBuilderExceptionTest extends AbstractLangTest {

    /**
     * Adds an accessible field to a JDK class whose fields are inaccessible when java.io is closed.
     */
    private static final class LabeledStream extends ByteArrayInputStream {
        private final String label;

        LabeledStream(final String label) {
            super(new byte[0]);
            this.label = label;
        }
    }

    /**
     * Holds a value without comparing it during the initial equality check.
     */
    private static class Sample {
        private final Object value;

        Sample(final Object value) {
            this.value = value;
        }
    }

    /**
     * Supplies a separate difference before the inherited field is compared.
     */
    private static final class SampleChild extends Sample {
        private final int number;

        SampleChild(final Object value, final int number) {
            super(value);
            this.number = number;
        }
    }

    /**
     * Adds a field that list equality ignores and counts calls to the initial equality check.
     */
    private static final class TaggedList extends ArrayList<String> {
        private static final long serialVersionUID = 1L;
        private transient int comparisons;
        private final int tag;

        TaggedList(final int tag) {
            this.tag = tag;
        }

        @Override
        public boolean equals(final Object other) {
            comparisons++;
            return super.equals(other);
        }

        @Override
        public int hashCode() {
            return super.hashCode();
        }
    }

    /**
     * Throws the supplied exception when its value is compared.
     */
    private static final class ThrowingValue {
        private final Throwable failure;

        ThrowingValue(final Throwable failure) {
            this.failure = failure;
        }

        @Override
        public boolean equals(final Object other) {
            throw ExceptionUtils.asRuntimeException(failure);
        }

        @Override
        public int hashCode() {
            return 0;
        }
    }

    /**
     * Configures a reflection diff with forced access.
     *
     * @param left the left object.
     * @param right the right object.
     * @param <T> the object type.
     * @return the configured builder.
     */
    private static <T> ReflectionDiffBuilder.Builder<T> builder(final T left, final T right) {
        return ReflectionDiffBuilder.<T>builder().setDiffBuilder(DiffBuilder.<T>builder().setLeft(left).setRight(right).build()).setForceAccessible(true);
    }

    /**
     * Includes exception types that can also arise from reflection.
     *
     * @return the exceptions to throw from field comparisons.
     */
    static Stream<Throwable> comparisonFailures() {
        return Stream.of(new IllegalStateException(), new IllegalArgumentException(), new SecurityException(), new NullPointerException(),
                new AssertionError());
    }

    @ParameterizedTest
    @MethodSource("comparisonFailures")
    void testArrayElementComparisonFailure(final Throwable failure) {
        final Sample left = new Sample(new Object[] { "same", new ThrowingValue(failure) });
        final Sample right = new Sample(new Object[] { "same", new Object() });
        final ReflectionDiffBuilder<Sample> diff = builder(left, right).build();
        assertSame(failure, assertThrows(failure.getClass(), diff::build));
        assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences());
    }

    @Test
    void testDisabledAccessSkipsComparison() {
        final Sample left = new Sample(new ThrowingValue(new IllegalStateException()));
        final Sample right = new Sample(new Object());
        assertEquals(0, builder(left, right).setForceAccessible(false).build().build().getNumberOfDiffs());
    }

    @Test
    void testDisabledEqualityCheckComparesFields() {
        final TaggedList left = new TaggedList(1);
        final DiffBuilder<TaggedList> fields = DiffBuilder.<TaggedList>builder().setLeft(left).setRight(new TaggedList(2)).setTestObjectsEquals(false).build();
        final DiffResult<TaggedList> result = ReflectionDiffBuilder.<TaggedList>builder().setDiffBuilder(fields).setForceAccessible(true).build().build();
        assertEquals(0, left.comparisons);
        assertEquals(1, result.getNumberOfDiffs());
        assertEquals("tag", result.getDiffs().get(0).getFieldName());
    }

    @Test
    void testEqualObjectsOfDifferentClassesSkipFieldReads() {
        final TaggedList left = new TaggedList(1);
        final List<String> right = Collections.emptyList();
        final ReflectionDiffBuilder<List<String>> diff = builder(left, right).build();
        assertEquals(0, diff.build().getNumberOfDiffs());
        assertEquals(1, left.comparisons);
    }

    @Test
    void testExcludedFieldSkipsComparison() {
        final SampleChild left = new SampleChild(new ThrowingValue(new IllegalStateException()), 1);
        final SampleChild right = new SampleChild(new Object(), 2);
        final DiffResult<SampleChild> result = builder(left, right).setExcludeFieldNames("value").build().build();
        assertEquals(1, result.getNumberOfDiffs());
        assertEquals("number", result.getDiffs().get(0).getFieldName());
    }

    @ParameterizedTest
    @MethodSource("comparisonFailures")
    void testFieldComparisonFailure(final Throwable failure) {
        final Sample left = new Sample(new ThrowingValue(failure));
        final Sample right = new Sample(new Object());
        final ReflectionDiffBuilder<Sample> diff = builder(left, right).get();
        assertSame(failure, assertThrows(failure.getClass(), diff::build));
        assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences());
    }

    @Test
    void testInaccessibleSuperclassFields() {
        final DiffResult<LabeledStream> result = builder(new LabeledStream("left"), new LabeledStream("right")).build().build();
        assertEquals(1, result.getNumberOfDiffs());
        final Diff<?> diff = result.getDiffs().get(0);
        assertEquals("label", diff.getFieldName());
        assertEquals("left", diff.getLeft());
        assertEquals("right", diff.getRight());
    }

    @Test
    void testIncompatibleFieldReceiver() {
        final ReflectionDiffBuilder<Object> diff = builder(new Sample("left"), new Object()).build();
        assertThrows(IllegalArgumentException.class, diff::build);
        assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences());
    }

    @Test
    void testInheritedFieldFailurePreventsPartialResult() {
        final IllegalStateException failure = new IllegalStateException();
        final SampleChild left = new SampleChild(new ThrowingValue(failure), 1);
        final SampleChild right = new SampleChild(new Object(), 2);
        final DiffBuilder<SampleChild> fields = DiffBuilder.<SampleChild>builder().setLeft(left).setRight(right).build();
        final ReflectionDiffBuilder<SampleChild> diff = ReflectionDiffBuilder.<SampleChild>builder().setDiffBuilder(fields).setForceAccessible(true).build();
        assertSame(failure, assertThrows(IllegalStateException.class, diff::build));
        assertEquals(0, fields.build().getNumberOfDiffs());
        assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences());
    }

    @ParameterizedTest
    @MethodSource("comparisonFailures")
    void testRetryPreservesExistingDifferences(final Throwable failure) {
        final Object[] values = { new ThrowingValue(failure) };
        final SampleChild left = new SampleChild(values, 1);
        final SampleChild right = new SampleChild(new Object[] { "same" }, 2);
        final DiffBuilder<SampleChild> fields = DiffBuilder.<SampleChild>builder().setLeft(left).setRight(right).build().append("manual", 3, 4);
        final DiffResult<SampleChild> previous = fields.build();
        final Diff<?> manual = previous.getDiffs().get(0);
        final ReflectionDiffBuilder<SampleChild> diff = ReflectionDiffBuilder.<SampleChild>builder().setDiffBuilder(fields).setForceAccessible(true).build();

        assertSame(failure, assertThrows(failure.getClass(), diff::build));
        assertEquals(1, previous.getNumberOfDiffs());
        assertEquals(1, fields.build().getNumberOfDiffs());
        assertSame(manual, fields.build().getDiffs().get(0));

        values[0] = "same";
        final DiffResult<SampleChild> result = diff.build();
        assertEquals(2, result.getNumberOfDiffs());
        assertSame(manual, result.getDiffs().get(0));
        assertEquals("number", result.getDiffs().get(1).getFieldName());
    }
}
