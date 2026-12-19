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

import static org.apache.commons.lang3.LangAssertions.assertNullPointerException;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertIterableEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests {@link DiffResult}.
 */
class DiffResultTest extends AbstractLangTest {

    private static final class EmptyClass {
        // empty
    }

    private static final class SimpleClass implements Diffable<SimpleClass> {
        static String getFieldName() {
            return "booleanField";
        }

        private final boolean booleanField;

        SimpleClass(final boolean booleanField) {
            this.booleanField = booleanField;
        }

        @Override
        public DiffResult<SimpleClass> diff(final SimpleClass obj) {
            return DiffBuilder.<SimpleClass>builder().setLeft(this).setRight(obj).setStyle(SHORT_STYLE).build()
                    .append(getFieldName(), booleanField, obj.booleanField).build();
        }
    }

    private static final ToStringStyle SHORT_STYLE = ToStringStyle.SHORT_PREFIX_STYLE;

    private static final SimpleClass SIMPLE_FALSE = new SimpleClass(false);

    private static final SimpleClass SIMPLE_TRUE = new SimpleClass(true);

    /**
     * Supplies direct style calls and builders that finish while the diff is still formatting the same object.
     *
     * @return whether to use a builder and the style for the other output.
     */
    private static Stream<Arguments> overlappingOutputs() {
        final ToStringStyle customEnd = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                appendContentEnd(buffer);
            }
        };
        return Stream.of(Arguments.of(false, ToStringStyle.DEFAULT_STYLE), Arguments.of(false, ToStringStyle.SIMPLE_STYLE),
                Arguments.of(true, ToStringStyle.DEFAULT_STYLE), Arguments.of(true, ToStringStyle.SIMPLE_STYLE), Arguments.of(true, customEnd));
    }

    private final DiffResult<SimpleClass> simpleResult = SIMPLE_TRUE.diff(SIMPLE_FALSE);

    /**
     * Checks that formatting releases both roots and isolates subsequent tests if an assertion fails.
     *
     * @param render the formatting operation, including any expected exception checks.
     */
    private void assertRootsReleased(final Runnable render) {
        final SimpleClass left = simpleResult.getLeft();
        final SimpleClass right = simpleResult.getRight();
        try {
            render.run();
            assertFalse(ToStringStyle.isRegistered(left));
            assertFalse(ToStringStyle.isRegistered(right));
        } finally {
            ToStringStyle.unregister(left);
            ToStringStyle.unregister(right);
        }
    }

    @Test
    void testDefaultStyle() {
        final DiffResult<SimpleClass> diffResult = new DiffResult<>(SIMPLE_TRUE, SIMPLE_FALSE, simpleResult.getDiffs(), ToStringStyle.DEFAULT_STYLE,
                DiffBuilder.TO_STRING_FORMAT);
        assertEquals(ToStringStyle.DEFAULT_STYLE, diffResult.getToStringStyle());
    }

    @Test
    void testIterator() {
        final List<Diff<?>> diffs = simpleResult.getDiffs();
        assertEquals(1, diffs.size());
        assertIterableEquals(diffs, simpleResult);
    }

    @Test
    void testLeftAndRightGetters() {
        assertSame(SIMPLE_TRUE, simpleResult.getLeft());
        assertSame(SIMPLE_FALSE, simpleResult.getRight());
    }

    @Test
    void testListIsNonModifiable() {
        final List<Diff<?>> diffs = simpleResult.getDiffs();
        assertEquals(1, simpleResult.getNumberOfDiffs());
        assertThrows(UnsupportedOperationException.class, () -> diffs.remove(0));
    }

    @Test
    void testNoDifferencesString() {
        assertEquals(DiffResult.OBJECTS_SAME_STRING, SIMPLE_TRUE.diff(SIMPLE_TRUE).toString());
    }

    @Test
    void testNullLhs() {
        assertNullPointerException(() -> new DiffResult<>(null, SIMPLE_FALSE, simpleResult.getDiffs(), SHORT_STYLE, DiffBuilder.TO_STRING_FORMAT));
    }

    @Test
    void testNullList() {
        assertNullPointerException(() -> new DiffResult<>(SIMPLE_TRUE, SIMPLE_FALSE, null, SHORT_STYLE, DiffBuilder.TO_STRING_FORMAT));
    }

    @Test
    void testNullRhs() {
        assertNullPointerException(() -> new DiffResult<>(SIMPLE_TRUE, null, simpleResult.getDiffs(), SHORT_STYLE, DiffBuilder.TO_STRING_FORMAT));
    }

    @Test
    void testToStringDoesNotRestoreRootCompletedByStyle() {
        final SimpleClass left = simpleResult.getLeft();
        final ToStringBuilder enclosing = new ToStringBuilder(left);
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                super.appendEnd(buffer, object);
                enclosing.build();
                throw new IllegalStateException("Cannot finish output");
            }
        };
        assertRootsReleased(() -> assertThrows(IllegalStateException.class, () -> simpleResult.toString(style)));
    }

    @Test
    void testToStringFormat() {
        // @formatter:off
        final DiffResult<EmptyClass> result = DiffBuilder.<EmptyClass>builder()
                .setLeft(new EmptyClass())
                .setRight(new EmptyClass())
                .setStyle(ToStringStyle.SHORT_PREFIX_STYLE)
                .setToStringFormat("%s <> %s")
                .build()
                .append("test", false, true)
                .build();
        // @formatter:on
        assertEquals("DiffResultTest.EmptyClass[test=false] <> DiffResultTest.EmptyClass[test=true]", result.toString());
    }

    @ParameterizedTest
    @CsvSource({ "appendStart, false, false", "appendStart, true, false", "appendFieldStart, false, false", "appendFieldStart, true, false",
            "appendEnd, false, false", "appendEnd, true, false", "appendStart, true, true" })
    void testToStringKeepsRootRegisteredByAnotherBuffer(final String failingMethod, final boolean registerFirst, final boolean reuseBuffer) {
        final SimpleClass left = simpleResult.getLeft();
        final StringBuffer other = new StringBuffer();
        if (reuseBuffer) {
            new ToStringBuilder(new Object(), SHORT_STYLE, other).build();
            other.setLength(0);
        }
        final IllegalStateException failure = new IllegalStateException(failingMethod);
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                startOtherOutput("appendEnd");
            }

            @Override
            protected void appendFieldStart(final StringBuffer buffer, final String fieldName) {
                startOtherOutput("appendFieldStart");
            }

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                if (registerFirst) {
                    super.appendStart(buffer, object);
                }
                startOtherOutput("appendStart");
            }

            private void startOtherOutput(final String method) {
                if (failingMethod.equals(method)) {
                    SHORT_STYLE.appendStart(other, left);
                    throw failure;
                }
            }
        };
        try {
            assertSame(failure, assertThrows(IllegalStateException.class, () -> simpleResult.toString(style)));
            assertTrue(ToStringStyle.isRegistered(left));
            assertFalse(ToStringStyle.isRegistered(simpleResult.getRight()));
        } finally {
            SHORT_STYLE.appendEnd(other, left);
            ToStringStyle.unregister(simpleResult.getRight());
        }
        assertFalse(ToStringStyle.isRegistered(left));
    }

    @ParameterizedTest
    @MethodSource("overlappingOutputs")
    void testToStringKeepsRootWhenAnotherBufferFinishesFirst(final boolean useBuilder, final ToStringStyle otherStyle) {
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                super.appendStart(buffer, object);
                if (useBuilder) {
                    new ToStringBuilder(object, otherStyle).build();
                } else {
                    final StringBuffer other = new StringBuffer();
                    otherStyle.appendStart(other, object);
                    otherStyle.appendEnd(other, object);
                }
                assertTrue(ToStringStyle.isRegistered(object));
            }
        };
        assertRootsReleased(() -> simpleResult.toString(style));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testToStringKeepsRootWhenCompletedBufferIsReused(final boolean fail) {
        final SimpleClass root = simpleResult.getLeft();
        final DiffResult<SimpleClass> result = DiffBuilder.<SimpleClass>builder().setLeft(root).setRight(root).setTestObjectsEquals(false).build()
                .append("field", 1, 2).build();
        final IllegalStateException failure = new IllegalStateException("Cannot finish right side");

        class ReusingStyle extends StandardToStringStyle {
            private static final long serialVersionUID = 1L;

            private StringBuffer first;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                super.appendEnd(buffer, object);
                if (first == null) {
                    first = buffer;
                } else {
                    first.setLength(0);
                    SHORT_STYLE.appendStart(first, object);
                    if (fail) {
                        throw failure;
                    }
                }
            }
        }
        final ReusingStyle style = new ReusingStyle();
        try {
            if (fail) {
                assertSame(failure, assertThrows(IllegalStateException.class, () -> result.toString(style)));
            } else {
                result.toString(style);
            }
            assertTrue(ToStringStyle.isRegistered(root));
        } finally {
            SHORT_STYLE.appendEnd(style.first, root);
        }
        assertFalse(ToStringStyle.isRegistered(root));
    }

    @Test
    void testToStringOutput() {
        // @formatter:off
        final DiffResult<EmptyClass> result = DiffBuilder.<EmptyClass>builder()
                .setLeft(new EmptyClass())
                .setRight(new EmptyClass())
                .setStyle(ToStringStyle.SHORT_PREFIX_STYLE)
                .build()
                .append("test", false, true)
                .build();
        // @formatter:on
        assertEquals("DiffResultTest.EmptyClass[test=false] differs from DiffResultTest.EmptyClass[test=true]", result.toString());
    }

    @ParameterizedTest
    @ValueSource(booleans = true)
    @ValueSource(chars = 'x')
    @ValueSource(ints = 42)
    void testToStringPreservesEnclosingRoots(final Object value) {
        final DiffResult<Object> result = DiffBuilder.builder().setLeft(value).setRight(SIMPLE_FALSE).setStyle(ToStringStyle.SIMPLE_STYLE).build()
                .append("field", value, "other").build();
        final ToStringBuilder left = new ToStringBuilder(result.getLeft());
        final ToStringBuilder right = new ToStringBuilder(result.getRight());
        try {
            assertEquals(value + " differs from other", result.toString());
            assertTrue(ToStringStyle.isRegistered(result.getLeft()));
            assertTrue(ToStringStyle.isRegistered(result.getRight()));
        } finally {
            left.build();
            right.build();
        }
    }

    @ParameterizedTest(name = "failOnStart={0}, failOnLeft={1}")
    @CsvSource({ "true, true", "true, false", "false, true", "false, false" })
    void testToStringPreservesEnclosingRootWhenStyleThrows(final boolean failOnStart, final boolean failOnLeft) {
        final SimpleClass failing = failOnLeft ? simpleResult.getLeft() : simpleResult.getRight();
        final SimpleClass registered = failOnStart ? simpleResult.getRight() : simpleResult.getLeft();
        final SimpleClass other = failOnStart ? simpleResult.getLeft() : simpleResult.getRight();
        final IllegalStateException failure = new IllegalStateException("Cannot format root");
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                super.appendEnd(buffer, object);
                if (!failOnStart && object == failing) {
                    throw failure;
                }
            }

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                super.appendStart(buffer, object);
                if (failOnStart && object == failing) {
                    throw failure;
                }
            }
        };
        final ToStringBuilder enclosing = new ToStringBuilder(registered);
        try {
            assertSame(failure, assertThrows(IllegalStateException.class, () -> simpleResult.toString(style)));
            assertTrue(ToStringStyle.isRegistered(registered));
            assertFalse(ToStringStyle.isRegistered(other));
        } finally {
            enclosing.build();
            ToStringStyle.unregister(other);
        }
    }

    @Test
    void testToStringReleasesLeftTraversalWhenRightFieldThrows() {
        final SimpleClass child = new SimpleClass(true);
        final Object failing = new Object();
        final IllegalStateException failure = new IllegalStateException("Cannot format right field");
        class FailingStyle extends RecursiveToStringStyle {
            private static final long serialVersionUID = 1L;

            private StringBuffer leftBuffer;

            @Override
            public void appendDetail(final StringBuffer buffer, final String fieldName, final Object value) {
                if (value == failing) {
                    throw failure;
                }
                if (value == child) {
                    leftBuffer = buffer;
                }
                super.appendDetail(buffer, fieldName, value);
            }
        }
        final FailingStyle style = new FailingStyle();
        final DiffResult<SimpleClass> result = DiffBuilder.<SimpleClass>builder().setLeft(SIMPLE_TRUE).setRight(SIMPLE_FALSE).setStyle(style).build()
                .append("child", child, failing).build();
        assertRootsReleased(() -> assertSame(failure, assertThrows(IllegalStateException.class, result::toString)));
        style.leftBuffer.setLength(0);
        final String output = new ToStringBuilder(SIMPLE_TRUE, style, style.leftBuffer).append("child", child).build();
        assertTrue(output.contains("booleanField=true"), output);
    }

    @ParameterizedTest(name = "afterSuper={0}, failOnEnd={1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testToStringReleasesRootsRegisteredByAppendEnd(final boolean afterSuper, final boolean failOnEnd) {
        final IllegalStateException failure = new IllegalStateException("Cannot finish output");
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                if (afterSuper) {
                    super.appendEnd(buffer, object);
                }
                appendClassName(buffer, object);
                if (failOnEnd) {
                    throw failure;
                }
                if (!afterSuper) {
                    super.appendEnd(buffer, object);
                }
            }

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                appendContentStart(buffer);
            }
        };
        assertRootsReleased(() -> {
            if (failOnEnd) {
                assertSame(failure, assertThrows(IllegalStateException.class, () -> simpleResult.toString(style)));
            } else {
                simpleResult.toString(style);
            }
        });
    }

    @ParameterizedTest(name = "failOnLeft={0}")
    @ValueSource(booleans = { false, true })
    void testToStringReleasesRootsWhenFieldThrows(final boolean failOnLeft) {
        final StringBuilder left = new StringBuilder("left");
        final StringBuilder right = new StringBuilder("right");
        final IllegalStateException failure = new IllegalStateException("Cannot format field");
        final Object value = new Object() {
            @Override
            public String toString() {
                throw failure;
            }
        };
        final DiffResult<StringBuilder> result = DiffBuilder.<StringBuilder>builder().setLeft(left).setRight(right).build()
                .append("field", failOnLeft ? value : "ok", failOnLeft ? "ok" : value).build();
        try {
            assertSame(failure, assertThrows(IllegalStateException.class, result::toString));
            assertEquals("left,right", new ToStringBuilder(new Object(), ToStringStyle.SIMPLE_STYLE).append(left).append(right).build());
        } finally {
            ToStringStyle.unregister(left);
            ToStringStyle.unregister(right);
        }
    }

    @Test
    void testToStringSpecifyStyleOutput() {
        final DiffResult<SimpleClass> result = SIMPLE_FALSE.diff(SIMPLE_TRUE);
        assertEquals(result.getToStringStyle(), SHORT_STYLE);

        // @formatter:off
        final String lhsString = new ToStringBuilder(SIMPLE_FALSE, ToStringStyle.MULTI_LINE_STYLE)
                .append(SimpleClass.getFieldName(), SIMPLE_FALSE.booleanField)
                .build();

        final String rhsString = new ToStringBuilder(SIMPLE_TRUE, ToStringStyle.MULTI_LINE_STYLE)
                .append(SimpleClass.getFieldName(), SIMPLE_TRUE.booleanField)
                .build();
        // @formatter:on

        assertEquals(String.format("%s differs from %s", lhsString, rhsString), result.toString(ToStringStyle.MULTI_LINE_STYLE));
    }
}
