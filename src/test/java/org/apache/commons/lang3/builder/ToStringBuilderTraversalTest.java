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
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.ref.Reference;
import java.util.Map;
import java.util.Set;
import java.util.function.BiConsumer;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.stream.Stream;

import org.apache.commons.lang3.StringUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Named;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests visited-object ownership across builder traversals.
 */
class ToStringBuilderTraversalTest extends AbstractBuilderTest {

    private static final class FailingStyle extends RecursiveToStringStyle {

        private static final long serialVersionUID = 1L;
        private final Object failure;

        FailingStyle(final Object failure) {
            this.failure = failure;
        }

        @Override
        public void appendDetail(final StringBuffer buffer, final String fieldName, final Object value) {
            if (value == failure) {
                throw new IllegalStateException("Cannot render field");
            }
            super.appendDetail(buffer, fieldName, value);
        }
    }

    private static final class IdentityOnly {

        @Override
        public boolean equals(final Object other) {
            throw new AssertionError("Traversal must not call equals()");
        }

        @Override
        public int hashCode() {
            throw new AssertionError("Traversal must not call hashCode()");
        }
    }

    static Stream<BiConsumer<ToStringBuilder, Object[]>> appenders() {
        // @formatter:off
        return Stream.of(
                (builder, array) -> builder.append((Object) array),
                (builder, array) -> builder.append(array),
                (builder, array) -> builder.append("value", (Object) array),
                (builder, array) -> builder.append("value", array),
                (builder, array) -> builder.append("value", (Object) array, true),
                (builder, array) -> builder.append("value", array, true));
        // @formatter:on
    }

    /**
     * Fails the last setter invoked by the selected reflection builder constructor.
     *
     * @param root the object being formatted.
     * @param style the style used to start the output.
     * @param buffer the output buffer.
     * @param value the value visited by the failing setter.
     * @param configureNulls whether to use the constructor with the null exclusion setting.
     */
    private static void assertConfigurationFailure(final Object root, final ToStringStyle style, final StringBuffer buffer, final Object value,
            final boolean configureNulls) {
        final IllegalStateException failure = new IllegalStateException("Cannot configure builder");
        assertSame(failure, assertThrows(IllegalStateException.class, () -> {
            if (configureNulls) {
                new ReflectionToStringBuilder(root, style, buffer, null, false, false, false) {
                    @Override
                    public void setExcludeNullValues(final boolean excludeNullValues) {
                        append(value);
                        throw failure;
                    }
                };
            } else {
                new ReflectionToStringBuilder(root, style, buffer, null, false, false) {
                    @Override
                    public void setAppendStatics(final boolean appendStatics) {
                        append(value);
                        throw failure;
                    }
                };
            }
        }));
    }

    /**
     * Starts a direct output that visits a value before throwing from its content callback.
     *
     * @param buffer the output buffer.
     * @param root the object being formatted.
     * @param value the value visited by the callback.
     */
    private static void assertDirectStartFailure(final StringBuffer buffer, final Object root, final Object value) {
        final IllegalStateException failure = new IllegalStateException("Cannot start output");
        final ToStringStyle style = new RecursiveToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendContentStart(final StringBuffer output) {
                if (output == buffer) {
                    append(output, "prefix", value, Boolean.TRUE);
                    throw failure;
                }
                super.appendContentStart(output);
            }
        };
        assertSame(failure, assertThrows(IllegalStateException.class, () -> style.appendStart(buffer, root)));
    }

    private static void assertNoVisitedObjects() {
        assertNull(ToStringStyle.getActiveTraversal(), "The traversal must have ended");
        final Map<?, ?> direct = ToStringStyle.getDirectTraversals().get();
        assertTrue(direct == null || direct.isEmpty(), "Completed direct style output must release its traversal");
    }

    /**
     * Checks startup failure with and without a builder managing the style.
     *
     * @param builder whether to start through a builder.
     * @param style the failing style.
     * @param root the object being formatted.
     */
    private static void assertStartFailure(final boolean builder, final ToStringStyle style, final Object root) {
        if (builder) {
            assertThrows(IllegalStateException.class, () -> new ToStringBuilder(root, style));
        } else {
            assertThrows(IllegalStateException.class, () -> style.appendStart(new StringBuffer(), root));
        }
    }

    /**
     * Supplies each combination of two independent output settings.
     *
     * @return all four boolean pairs.
     */
    static Stream<Arguments> booleanPairs() {
        return Stream.of(Arguments.of(false, false), Arguments.of(false, true), Arguments.of(true, false), Arguments.of(true, true));
    }

    /**
     * Supplies both kinds of builder that invoke the style callbacks.
     *
     * @return the named builder factories.
     */
    static Stream<Named<BiFunction<Object, ToStringStyle, ToStringBuilder>>> builderFactories() {
        final BiFunction<Object, ToStringStyle, ToStringBuilder> manual = ToStringBuilder::new;
        final BiFunction<Object, ToStringStyle, ToStringBuilder> reflection = ReflectionToStringBuilder::new;
        return Stream.of(Named.of("ToStringBuilder", manual), Named.of("ReflectionToStringBuilder", reflection));
    }

    private static Set<?> builderVisited(final ToStringBuilder builder) {
        return builder.getTraversal().getVisited();
    }

    private static String identityDetailPrefix(final Object object) {
        return expectedIdentity(object) + "[";
    }

    /**
     * Exercises failures before and after the style's normal cleanup, with either builder opened first.
     *
     * @return the builder factory, whether the other builder starts first, whether the style performs its cleanup, and whether it registers the root.
     */
    static Stream<Arguments> interleavedBuilders() {
        return builderFactories().flatMap(factory -> Stream.of(false, true).flatMap(register -> Stream.of(
                Arguments.of(factory, false, false, register), Arguments.of(factory, false, true, register),
                Arguments.of(factory, true, false, register), Arguments.of(factory, true, true, register))));
    }

    static Stream<Consumer<ToStringBuilder>> primitiveAppenders() {
        // @formatter:off
        return Stream.of(
                builder -> builder.append(true),
                builder -> builder.append("value", true),
                builder -> builder.append(new boolean[] {true}),
                builder -> builder.append("value", new boolean[] {true}),
                builder -> builder.append("value", new boolean[] {true}, true),
                builder -> builder.append((byte) 1),
                builder -> builder.append("value", (byte) 1),
                builder -> builder.append(new byte[] {1}),
                builder -> builder.append("value", new byte[] {1}),
                builder -> builder.append("value", new byte[] {1}, true),
                builder -> builder.append('a'),
                builder -> builder.append("value", 'a'),
                builder -> builder.append(new char[] {'a'}),
                builder -> builder.append("value", new char[] {'a'}),
                builder -> builder.append("value", new char[] {'a'}, true),
                builder -> builder.append(1.0),
                builder -> builder.append("value", 1.0),
                builder -> builder.append(new double[] {1}),
                builder -> builder.append("value", new double[] {1}),
                builder -> builder.append("value", new double[] {1}, true),
                builder -> builder.append(1.0f),
                builder -> builder.append("value", 1.0f),
                builder -> builder.append(new float[] {1}),
                builder -> builder.append("value", new float[] {1}),
                builder -> builder.append("value", new float[] {1}, true),
                builder -> builder.append(1),
                builder -> builder.append("value", 1),
                builder -> builder.append(new int[] {1}),
                builder -> builder.append("value", new int[] {1}),
                builder -> builder.append("value", new int[] {1}, true),
                builder -> builder.append(1L),
                builder -> builder.append("value", 1L),
                builder -> builder.append(new long[] {1}),
                builder -> builder.append("value", new long[] {1}),
                builder -> builder.append("value", new long[] {1}, true),
                builder -> builder.append((short) 1),
                builder -> builder.append("value", (short) 1),
                builder -> builder.append(new short[] {1}),
                builder -> builder.append("value", new short[] {1}),
                builder -> builder.append("value", new short[] {1}, true));
        // @formatter:on
    }

    /**
     * Exercises failures with a new root and one already registered by another builder.
     *
     * @return the builder factories and whether to reuse the registered root.
     */
    static Stream<Arguments> registrationStates() {
        return builderFactories().flatMap(factory -> Stream.of(Arguments.of(factory, false), Arguments.of(factory, true)));
    }

    /**
     * Supplies ways to remove an entry from the public cycle registry.
     *
     * @return the registry operations.
     */
    static Stream<Named<BiConsumer<Map<Object, Object>, Object>>> registryRemovals() {
        return Stream.of(Named.of("remove", Map::remove), Named.of("keySet", (registry, root) -> registry.keySet().remove(root)),
                Named.of("clear", (registry, root) -> registry.clear()));
    }

    static Stream<ToStringStyle> styles() {
        return Stream.of(new RecursiveToStringStyle(), new MultilineRecursiveToStringStyle());
    }

    private final Object orphan = new Object();

    /**
     * Checks that a failure on a borrowed buffer preserves its registration and only the earlier visits.
     *
     * @param shared the value to retry after the failure.
     * @param failure the failing operation on the open buffer and root.
     */
    private void assertDirectTraversalPreserved(final Object shared, final BiConsumer<StringBuffer, Object> failure) {
        final StringBuffer buffer = new StringBuffer();
        final ToStringStyle style = new RecursiveToStringStyle();
        final Object root = new Object();
        final Object previous = new Object();
        style.appendStart(buffer, root);
        try {
            style.append(buffer, "previous", previous, Boolean.TRUE);
            final ToStringStyle.Traversal traversal = ToStringStyle.getTraversal(buffer);
            failure.accept(buffer, root);
            assertTrue(ToStringStyle.isRegistered(root));
            assertNotNull(ToStringStyle.getDirectTraversals().get());
            assertSame(traversal, ToStringStyle.getDirectTraversals().get().get(buffer));
            assertTrue(traversal.contains(previous));
            assertEquals(1, traversal.getVisited().size());
            style.append(buffer, "next", shared, Boolean.TRUE);
            assertTrue(buffer.toString().contains("next=" + identityDetailPrefix(shared)), buffer::toString);
        } finally {
            style.appendEnd(buffer, root);
        }
        assertOnlyOrphanRegistered();
    }

    /**
     * Checks that the registry contains only the root registered before the test.
     */
    private void assertOnlyOrphanRegistered() {
        assertTrue(ToStringStyle.isRegistered(orphan));
        assertEquals(1, ToStringStyle.getRegistry().size());
    }

    @BeforeEach
    void setUp() {
        new ReflectionToStringBuilder(orphan, new RecursiveToStringStyle());
    }

    @AfterEach
    void tearDown() {
        ToStringStyle.unregister(orphan);
        try {
            assertNoVisitedObjects();
        } finally {
            ToStringStyle.endStyleTraversal(true);
            ToStringStyle.getDirectTraversals().remove();
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testAbandonedNestedBuilderDoesNotRestoreRegistrationOnLaterFailure(final boolean directCompletion) {
        final Object root = new Object();
        final Object child = new Object() {
            @Override
            public String toString() {
                if (directCompletion) {
                    new ToStringBuilder(root);
                    final ToStringBuilder builder = new ToStringBuilder(root);
                    builder.getStyle().appendEnd(builder.getStringBuffer(), root);
                } else {
                    new ToStringBuilder(this);
                }
                return "child";
            }
        };
        new ToStringBuilder(new Object()).append(child).toString();
        assertOnlyOrphanRegistered();
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(directCompletion ? root : child);
        builder.setIncludeFieldNames("value").setExcludeFieldNames("value");
        try {
            assertThrows(IllegalStateException.class, builder::toString);
            assertOnlyOrphanRegistered();
        } finally {
            ToStringStyle.unregister(builder.getObject());
        }
    }

    @Test
    void testAppendFailureReleasesTraversal() {
        final Object failure = new Object();
        final ToStringBuilder builder = new ToStringBuilder(new Object(), new FailingStyle(failure));
        try {
            assertThrows(IllegalStateException.class, () -> builder.append(new Object[] { new Object(), failure }));
            assertNoVisitedObjects();
            assertNull(builderVisited(builder), "A failed append must release the builder's visited objects");
            assertTrue(ToStringStyle.isRegistered(builder.getObject()), "The builder can still be completed");
            builder.toString();
            assertOnlyOrphanRegistered();
            assertNull(builderVisited(builder));
        } finally {
            ToStringStyle.unregister(builder.getObject());
        }
        new ReflectionToStringBuilder(new Object[] { new Object() }, new RecursiveToStringStyle()).toString();
        assertNoVisitedObjects();
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testAppendsBeforeReflectionToString(final ToStringStyle style) {
        final Object shared = new Object();
        for (int i = 0; i < 10; i++) {
            final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Object[] { shared, new Object() }, style);
            builder.append("extra", shared);
            assertNoVisitedObjects();
            assertEquals(1, StringUtils.countMatches(builder.toString(), identityDetailPrefix(shared)));
            assertNoVisitedObjects();
            assertNull(builderVisited(builder));
        }
        assertOnlyOrphanRegistered();
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testBuilderAndDirectStyleAppendsShareVisitedObjects(final ToStringStyle style) {
        final Object shared = new Object();
        final ToStringBuilder builder = new ToStringBuilder(new Object(), style).append(shared);
        style.append(builder.getStringBuffer(), "direct", shared, Boolean.TRUE);
        final String result = builder.append(shared).toString();
        assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(shared)));
        assertNull(builderVisited(builder));
        assertNoVisitedObjects();
    }

    @Test
    void testCollectedVisitedReferencesAreRemoved() {
        final ToStringBuilder builder = new ToStringBuilder(new Object(), new RecursiveToStringStyle());
        builder.append(new Object());
        final Set<?> visited = builderVisited(builder);
        final Reference<?> reference = (Reference<?>) visited.iterator().next();
        // Exercise queue cleanup deterministically without depending on the garbage collector's scheduling.
        reference.clear();
        reference.enqueue();
        final Object next = new Object();
        builder.append(next);
        assertEquals(1, visited.size());
        assertEquals(1, StringUtils.countMatches(builder.toString(), identityDetailPrefix(next)));
        assertNoVisitedObjects();
    }

    @Test
    void testCompletionClearsAbandonedRegistrationForSameRoot() {
        new ToStringBuilder(orphan).toString();
        assertTrue(ToStringStyle.getRegistry().isEmpty());
    }

    /**
     * A failed callback must respect a nested builder that completed or replaced the registration.
     *
     * @param replace whether to start another builder after completing the nested output.
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testCompletionFailureKeepsNestedBuilderChanges(final boolean replace) {
        final Object root = new Object();
        final ToStringBuilder nested = new ToStringBuilder(root);
        final ToStringStyle style = new StandardToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                nested.toString();
                if (replace) {
                    new ToStringBuilder(object);
                }
                throw new IllegalStateException("Cannot complete output");
            }
        };
        try {
            assertThrows(IllegalStateException.class, new ToStringBuilder(root, style)::toString);
            assertEquals(replace, ToStringStyle.isRegistered(root));
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest
    @MethodSource("registrationStates")
    void testCompletionFailureReleasesTraversal(final BiFunction<Object, ToStringStyle, ToStringBuilder> factory, final boolean alreadyRegistered) {
        final Object root = alreadyRegistered ? orphan : new Object();
        final ToStringStyle style = new RecursiveToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                if (object == root) {
                    throw new IllegalStateException("Cannot complete output");
                }
                super.appendEnd(buffer, object);
            }
        };
        final ToStringBuilder builder = factory.apply(root, style);
        try {
            builder.append(new Object[] { new Object() });
            assertThrows(IllegalStateException.class, builder::toString);
            assertOnlyOrphanRegistered();
            assertNoVisitedObjects();
            assertNull(builderVisited(builder));
        } finally {
            ToStringStyle.unregister(builder.getObject());
        }
    }

    @Test
    void testConstructorCallbackSharesVisitedObjects() {
        final Object root = new Object();
        final Object shared = new Object();
        final ToStringStyle style = new RecursiveToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                super.appendStart(buffer, object);
                if (object == root) {
                    append(buffer, "prefix", shared, Boolean.TRUE);
                }
            }
        };
        final ToStringBuilder builder = new ToStringBuilder(root, style);
        assertNoVisitedObjects();
        assertEquals(1, StringUtils.countMatches(builder.append(shared).toString(), identityDetailPrefix(shared)));
        assertNoVisitedObjects();
    }

    @ParameterizedTest(name = "builder={0}, registerFirst={1}")
    @MethodSource("booleanPairs")
    void testConstructorAndDirectStyleFailureAfterDelegation(final boolean builder, final boolean registerFirst) {
        final StringBuilder root = new StringBuilder("root value");
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendClassName(final StringBuffer buffer, final Object object) {
                if (registerFirst) {
                    super.appendClassName(buffer, object);
                }
                DEFAULT_STYLE.appendStart(buffer, object);
                throw new IllegalStateException("Cannot start output");
            }
        };
        try {
            assertStartFailure(builder, style, root);
            assertEquals("root value", new ToStringBuilder(new Object(), ToStringStyle.SIMPLE_STYLE).append(root).toString());
            assertOnlyOrphanRegistered();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest
    @MethodSource("builderFactories")
    void testConstructorFailureKeepsNestedBuilderRegistration(final BiFunction<Object, ToStringStyle, ToStringBuilder> factory) {
        final Object root = new Object();
        final ToStringStyle style = new StandardToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                super.appendStart(buffer, object);
                new ToStringBuilder(object);
                throw new IllegalStateException("Cannot start output");
            }
        };
        try {
            assertThrows(IllegalStateException.class, () -> factory.apply(root, style));
            assertTrue(ToStringStyle.isRegistered(root));
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest
    @MethodSource("registrationStates")
    void testConstructorFailureReleasesTraversal(final BiFunction<Object, ToStringStyle, ToStringBuilder> factory, final boolean alreadyRegistered) {
        final Object root = alreadyRegistered ? orphan : new Object();
        final ToStringStyle style = new RecursiveToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                super.appendStart(buffer, object);
                if (object == root) {
                    append(buffer, "prefix", new Object(), Boolean.TRUE);
                    throw new IllegalStateException("Cannot start output");
                }
            }
        };
        try {
            assertThrows(IllegalStateException.class, () -> factory.apply(root, style));
            assertOnlyOrphanRegistered();
            assertNoVisitedObjects();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest
    @MethodSource("primitiveAppenders")
    void testCustomPrimitiveFormattingSharesVisitedObjects(final Consumer<ToStringBuilder> appender) {
        final Object shared = new Object();
        final ToStringStyle style = new RecursiveToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            protected void appendFieldStart(final StringBuffer buffer, final String fieldName) {
                super.appendFieldStart(buffer, fieldName);
                appendInternal(buffer, fieldName, shared, true);
            }
        };
        final ToStringBuilder builder = new ToStringBuilder(new Object(), style).append(shared);
        appender.accept(builder);
        assertNoVisitedObjects();
        assertEquals(1, StringUtils.countMatches(builder.toString(), identityDetailPrefix(shared)));
    }

    @Test
    void testCustomSuperAndToStringFormattingShareVisitedObjects() {
        final Object shared = new Object();
        final ToStringStyle style = new RecursiveToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            public void appendSuper(final StringBuffer buffer, final String superToString) {
                appendInternal(buffer, null, shared, true);
            }

            @Override
            public void appendToString(final StringBuffer buffer, final String toString) {
                appendInternal(buffer, null, shared, true);
            }
        };
        final ToStringBuilder builder = new ToStringBuilder(new Object(), style).append(shared);
        builder.appendSuper("super").appendToString("delegate");
        assertNoVisitedObjects();
        assertEquals(1, StringUtils.countMatches(builder.toString(), identityDetailPrefix(shared)));
    }

    @Test
    void testDirectArrayAppendKeepsTraversalActiveBetweenItems() {
        final RecursiveToStringStyle style = new RecursiveToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            protected void appendDetail(final StringBuffer buffer, final String fieldName, final int index, final Object value) {
                assertNotNull(ToStringStyle.getActiveTraversal(), "The array traversal must survive between items, even without appendStart()");
                super.appendDetail(buffer, fieldName, index, value);
            }
        };
        final Object shared = new Object();
        final StringBuffer buffer = new StringBuffer();
        style.append(buffer, "array", new Object[] { shared, shared }, Boolean.TRUE);
        assertEquals(1, StringUtils.countMatches(buffer, identityDetailPrefix(shared)));
        assertNoVisitedObjects();
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testDirectStyleAppendThenBuilderCompletion(final ToStringStyle style) {
        for (int i = 0; i < 100; i++) {
            final Object shared = new Object();
            final ToStringBuilder builder = new ToStringBuilder(new Object(), style);
            style.append(builder.getStringBuffer(), "direct", shared, Boolean.TRUE);
            final String result = builder.append(shared).toString();
            assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(shared)));
            assertNull(builderVisited(builder));
            assertNoVisitedObjects();
        }
        assertOnlyOrphanRegistered();
    }

    @Test
    void testDirectStyleAppendThenBuilderCompletionWithoutOrphan() {
        ToStringStyle.unregister(orphan);
        for (int i = 0; i < 100; i++) {
            final ToStringBuilder builder = new ToStringBuilder(new Object(), new RecursiveToStringStyle());
            builder.getStyle().append(builder.getStringBuffer(), "direct", new Object(), Boolean.TRUE);
            builder.toString();
            assertNull(builderVisited(builder));
            assertNoVisitedObjects();
        }
        assertTrue(ToStringStyle.getRegistry().isEmpty());
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testDirectStyleCallsKeepSharedReferences(final ToStringStyle style) {
        final Object shared = new Object();
        Object graph = shared;
        for (int i = 0; i < 20; i++) {
            graph = new Object[] { graph, graph };
        }
        final StringBuffer buffer = new StringBuffer();
        final Object root = new Object();
        try {
            style.appendStart(buffer, root);
            style.append(buffer, "graph", new Object[] { graph, graph }, Boolean.TRUE);
            style.appendEnd(buffer, root);
            assertEquals(1, StringUtils.countMatches(buffer, identityDetailPrefix(shared)));
            assertTrue(buffer.length() < 10_000, "Shared references must not be expanded repeatedly");
            assertNoVisitedObjects();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @Test
    void testDirectStyleCompletionReleasesBuilderState() {
        final ToStringBuilder builder = new ToStringBuilder(new Object(), new RecursiveToStringStyle()).append(new Object());
        builder.getStyle().appendEnd(builder.getStringBuffer(), builder.getObject());
        assertNull(builderVisited(builder));
        assertNoVisitedObjects();
    }

    @ParameterizedTest(name = "builder={0}, nestedFailure={1}")
    @MethodSource("booleanPairs")
    void testDirectStyleStartBeforeEnclosingRegistration(final boolean builder, final boolean nestedFailure) {
        final Object root = new Object();
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendClassName(final StringBuffer buffer, final Object object) {
                final StringBuffer nested = new StringBuffer();
                if (nestedFailure) {
                    assertDirectStartFailure(nested, object, new Object());
                } else {
                    SIMPLE_STYLE.appendStart(nested, object);
                    SIMPLE_STYLE.appendEnd(nested, object);
                }
                assertOnlyOrphanRegistered();
                super.appendClassName(buffer, object);
                throw new IllegalStateException("Cannot start output");
            }
        };
        try {
            assertStartFailure(builder, style, root);
            assertOnlyOrphanRegistered();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testDirectStyleStartFailureAfterNestedCompletion(final boolean replace) {
        final Object root = new Object();
        final ToStringBuilder nested = new ToStringBuilder(root);
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendClassName(final StringBuffer buffer, final Object object) {
                nested.toString();
                if (replace) {
                    new ToStringBuilder(object);
                }
                super.appendClassName(buffer, object);
                throw new IllegalStateException("Cannot start output");
            }
        };
        try {
            assertThrows(IllegalStateException.class, () -> style.appendStart(new StringBuffer(), root));
            assertEquals(replace, ToStringStyle.isRegistered(root));
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @Test
    void testDirectStyleStartFailureBeforeSuperCall() {
        final Object root = new Object();
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                assertDirectStartFailure(buffer, object, new Object());
                assertOnlyOrphanRegistered();
                super.appendStart(buffer, object);
                throw new IllegalStateException("Cannot start output");
            }
        };
        try {
            assertThrows(IllegalStateException.class, () -> new ToStringBuilder(root, style));
            assertOnlyOrphanRegistered();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest(name = "sameRoot={0}, sameBuffer={1}")
    @MethodSource("booleanPairs")
    void testDirectStyleStartFailureInsideBuilderCallback(final boolean sameRoot, final boolean sameBuffer) {
        final Object owner = new Object();
        final Object root = sameRoot ? owner : new Object();
        final Object shared = new Object();
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendContentStart(final StringBuffer buffer) {
                assertDirectStartFailure(sameBuffer ? buffer : new StringBuffer(), root, shared);
                assertTrue(ToStringStyle.isRegistered(owner));
                super.appendContentStart(buffer);
            }
        };
        try {
            final ToStringBuilder builder = new ToStringBuilder(owner, style);
            final Set<?> visited = builderVisited(builder);
            builder.toString();
            assertNull(visited);
            assertOnlyOrphanRegistered();
        } finally {
            ToStringStyle.unregister(owner);
            ToStringStyle.unregister(root);
        }
    }

    @Test
    void testDirectStyleStartFailureKeepsDirectTraversal() {
        final Object shared = new Object();
        assertDirectTraversalPreserved(shared, (buffer, root) -> assertDirectStartFailure(buffer, root, shared));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testDirectStyleStartFailureKeepsNestedRegistration(final boolean builder) {
        final Object root = new IdentityOnly();
        final StringBuffer nested = new StringBuffer();
        final ToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendContentStart(final StringBuffer buffer) {
                if (builder) {
                    new ToStringBuilder(root, DEFAULT_STYLE, nested);
                } else {
                    DEFAULT_STYLE.appendStart(nested, root);
                }
                throw new IllegalStateException("Cannot start output");
            }
        };
        try {
            assertThrows(IllegalStateException.class, () -> style.appendStart(new StringBuffer(), root));
            assertTrue(ToStringStyle.isRegistered(root));
        } finally {
            ToStringStyle.DEFAULT_STYLE.appendEnd(nested, root);
        }
        assertOnlyOrphanRegistered();
        assertNoVisitedObjects();
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testDirectStyleStartFailureKeepsPartUnregistered(final boolean sameRoot) {
        final Object owner = new Object();
        final Object root = sameRoot ? owner : new Object();
        try (ToStringBuilder.Part part = new ToStringBuilder.Part(owner, ToStringStyle.SIMPLE_STYLE)) {
            assertDirectStartFailure(part.getStringBuffer(), root, new Object());
            assertOnlyOrphanRegistered();
            assertNull(builderVisited(part));
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest(name = "alreadyRegistered={0}, reuseBuffer={1}")
    @MethodSource("booleanPairs")
    void testDirectStyleStartFailureReleasesTraversal(final boolean alreadyRegistered, final boolean reuseBuffer) {
        final Object root = alreadyRegistered ? orphan : new StringBuilder("root value");
        final StringBuffer buffer = new StringBuffer();
        final Object previous = new Object();
        final ToStringBuilder enclosing = reuseBuffer ? new ToStringBuilder(orphan, new RecursiveToStringStyle(), buffer).append(previous) : null;
        final Object shared = new Object();
        try {
            assertDirectStartFailure(buffer, root, shared);
            assertOnlyOrphanRegistered();
            assertNoVisitedObjects();
            if (enclosing != null) {
                assertTrue(enclosing.getTraversal().contains(previous));
                assertEquals(1, builderVisited(enclosing).size());
                enclosing.toString();
            }
            if (!alreadyRegistered) {
                assertEquals("root value", new ToStringBuilder(new Object(), ToStringStyle.SIMPLE_STYLE).append(root).toString());
            }
            buffer.setLength(0);
            final String result = new ToStringBuilder(new Object(), new RecursiveToStringStyle(), buffer).append(shared).toString();
            assertTrue(result.contains(identityDetailPrefix(shared)), result);
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @Test
    void testDirectStyleStateSurvivesFailedBuilder() {
        final Object shared = new Object();
        final Object root = new Object();
        final Object failure = new Object();
        final Object[] failedRoot = { new Object(), failure };
        final RecursiveToStringStyle style = new RecursiveToStringStyle();
        final StringBuffer buffer = new StringBuffer();
        try {
            style.appendStart(buffer, root);
            style.append(buffer, "first", shared, Boolean.TRUE);
            assertThrows(IllegalStateException.class, () -> new ReflectionToStringBuilder(failedRoot, new FailingStyle(failure)).toString());
            style.append(buffer, "second", shared, Boolean.TRUE);
            style.appendEnd(buffer, root);
            assertEquals(1, StringUtils.countMatches(buffer, identityDetailPrefix(shared)));
            assertNoVisitedObjects();
        } finally {
            ToStringStyle.unregister(root);
            ToStringStyle.unregister(failedRoot);
        }
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testDirectStyleStateSurvivesIndependentBuilder(final ToStringStyle style) {
        final Object shared = new Object();
        final Object root = new Object();
        final StringBuffer buffer = new StringBuffer();
        try {
            style.appendStart(buffer, root);
            style.append(buffer, "first", shared, Boolean.TRUE);
            new ReflectionToStringBuilder(new Object[] { new Object() }, new RecursiveToStringStyle()).toString();
            style.append(buffer, "second", shared, Boolean.TRUE);
            style.appendEnd(buffer, root);
            assertEquals(1, StringUtils.countMatches(buffer, identityDetailPrefix(shared)));
            assertNoVisitedObjects();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testInterleavedBuildersKeepIndependentVisitedObjects(final ToStringStyle style) {
        final Object shared = new Object();
        final ToStringBuilder first = new ToStringBuilder(new Object(), style).append(shared);
        final ToStringBuilder second = new ToStringBuilder(new Object(), style).append(shared);
        assertEquals(1, StringUtils.countMatches(first.append(shared).toString(), identityDetailPrefix(shared)));
        assertEquals(1, StringUtils.countMatches(second.append(shared).toString(), identityDetailPrefix(shared)));
        assertNoVisitedObjects();
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testInterleavedDirectStyleOutputs(final ToStringStyle style) {
        final Object shared = new Object();
        final Object firstRoot = new Object();
        final Object secondRoot = new Object();
        final StringBuffer first = new StringBuffer();
        final StringBuffer second = new StringBuffer();
        try {
            style.appendStart(first, firstRoot);
            style.append(first, "first", shared, Boolean.TRUE);
            style.appendStart(second, secondRoot);
            style.append(second, "first", shared, Boolean.TRUE);
            style.append(first, "second", shared, Boolean.TRUE);
            style.appendEnd(first, firstRoot);
            style.append(second, "second", shared, Boolean.TRUE);
            style.appendEnd(second, secondRoot);
            assertEquals(1, StringUtils.countMatches(first, identityDetailPrefix(shared)));
            assertEquals(1, StringUtils.countMatches(second, identityDetailPrefix(shared)));
            assertNoVisitedObjects();
        } finally {
            ToStringStyle.unregister(firstRoot);
            ToStringStyle.unregister(secondRoot);
        }
    }

    @ParameterizedTest
    @MethodSource("appenders")
    void testManualAppendsReleaseTraversal(final BiConsumer<ToStringBuilder, Object[]> appender) {
        for (int i = 0; i < 10; i++) {
            final Object shared = new Object();
            final ToStringBuilder builder = new ToStringBuilder(new Object(), new RecursiveToStringStyle());
            appender.accept(builder, new Object[] { shared, shared });
            assertNoVisitedObjects();
            appender.accept(builder, new Object[] { shared });
            assertEquals(1, StringUtils.countMatches(builder.toString(), identityDetailPrefix(shared)));
            assertNoVisitedObjects();
            assertNull(builderVisited(builder));
        }
        assertOnlyOrphanRegistered();
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testNestedBuildersKeepSharedReferences(final ToStringStyle style) {
        final Object shared = new Object();
        final Object[] root = { new Object(), shared, new Object[] { shared } };
        final String result = new ReflectionToStringBuilder(root, style).toString();
        assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(shared)));
        assertNoVisitedObjects();
    }

    @Test
    void testNestedBuilderWithEarlierAppends() {
        final Object shared = new Object();
        final ReflectionToStringBuilder nested = new ReflectionToStringBuilder(new Object[] { shared }, new RecursiveToStringStyle());
        nested.append(shared);
        final ToStringBuilder outer = new ToStringBuilder(new Object());
        final String result = outer.append(nested).toString();
        assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(shared)));
        assertNoVisitedObjects();
        assertNull(builderVisited(nested));
    }

    @Test
    void testNestedBuilderWithEarlierAppendsJoinsVisitedObjects() {
        final Object shared = new Object();
        final ReflectionToStringBuilder nested = new ReflectionToStringBuilder(new Object[] { shared }, new RecursiveToStringStyle());
        nested.append(shared);
        final RecursiveToStringStyle style = new RecursiveToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            protected boolean accept(final Class<?> clazz) {
                return clazz != ReflectionToStringBuilder.class && super.accept(clazz);
            }
        };
        final ToStringBuilder outer = new ToStringBuilder(new Object(), style).append(new Object());
        final String result = outer.append(nested).append(shared).toString();
        assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(shared)));
        assertNoVisitedObjects();
    }

    @Test
    void testNullCompletionWithExistingBuffer() {
        final StringBuffer buffer = new StringBuffer("prefix");
        assertEquals("<null>", new ReflectionToStringBuilder(null, ToStringStyle.DEFAULT_STYLE, buffer).toString());
        assertEquals("prefix", buffer.toString());
        assertEquals("prefix<null>", new ToStringBuilder(null, ToStringStyle.DEFAULT_STYLE, buffer).toString());
        assertEquals("prefix<null>", buffer.toString());
    }

    @Test
    void testNullReflectionCompletionReleasesEarlierAppends() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(null, new RecursiveToStringStyle());
        builder.append(new Object[] { new Object() });
        assertEquals("<null>", builder.toString());
        assertNoVisitedObjects();
        assertNull(builderVisited(builder));
    }

    @Test
    void testOrphanWithEarlierAppendDoesNotPolluteLaterBuilders() {
        new ReflectionToStringBuilder(orphan, new RecursiveToStringStyle()).append(new Object[] { new Object() });
        for (int i = 0; i < 10; i++) {
            new ReflectionToStringBuilder(new Object[] { new Object() }, new RecursiveToStringStyle()).toString();
            assertNoVisitedObjects();
        }
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testReflectionArrayAppendSharesVisitedObjects(final ToStringStyle style) {
        final Object shared = new Object();
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Object[] { shared }, style);
        builder.reflectionAppendArray(new Object[] { shared });
        assertNoVisitedObjects();
        assertEquals(1, StringUtils.countMatches(builder.toString(), identityDetailPrefix(shared)));
        assertNoVisitedObjects();
    }

    @Test
    void testReflectionConstructorFailurePreservesActiveTraversal() {
        final Object root = new Object();
        final Object previous = new Object();
        final Object fromStyle = new Object();
        final Object fromSetter = new Object();
        final StringBuffer buffer = new StringBuffer();
        final StringBuffer nested = new StringBuffer();
        final ToStringStyle style = new RecursiveToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendContentStart(final StringBuffer output) {
                super.appendContentStart(output);
                if (output == buffer) {
                    append(output, "previous", previous, Boolean.TRUE);
                    assertConfigurationFailure(root, this, nested, fromSetter, false);
                    assertTrue(ToStringStyle.isRegistered(root));
                } else if (output == nested) {
                    append(output, "opening", fromStyle, Boolean.TRUE);
                }
            }
        };
        final String result = new ToStringBuilder(root, style, buffer).append("again", previous)
                .append("style", fromStyle).append("setter", fromSetter).toString();
        assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(previous)));
        assertTrue(result.contains("style=" + identityDetailPrefix(fromStyle)), result);
        assertTrue(result.contains("setter=" + identityDetailPrefix(fromSetter)), result);
        assertOnlyOrphanRegistered();
    }

    @Test
    void testReflectionConstructorFailurePreservesDirectOutput() {
        final Object shared = new Object();
        assertDirectTraversalPreserved(shared, (buffer, root) -> assertConfigurationFailure(root, new RecursiveToStringStyle(), buffer, shared, true));
    }

    @ParameterizedTest(name = "configureNulls={0}, sharedRoot={1}")
    @MethodSource("booleanPairs")
    void testReflectionConstructorFailureReleasesTraversal(final boolean configureNulls, final boolean sharedRoot) {
        final StringBuilder root = new StringBuilder("root value");
        final StringBuffer buffer = new StringBuffer();
        final ToStringStyle.Traversal traversal = ToStringStyle.getTraversal(buffer);
        try {
            try (ToStringBuilder.Part owner = sharedRoot ? new ToStringBuilder.Part(root, ToStringStyle.DEFAULT_STYLE) : null) {
                assertConfigurationFailure(root, new RecursiveToStringStyle(), buffer, new Object(), configureNulls);
                assertEquals(owner != null, ToStringStyle.isRegistered(root));
            }
            assertOnlyOrphanRegistered();
            assertNull(traversal.getVisited());
            assertNoVisitedObjects();
            assertEquals("root value", new ToStringBuilder(new Object(), ToStringStyle.SIMPLE_STYLE).append(root).toString());
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @Test
    void testReflectionConstructorRecoversFromCaughtAppendFailure() {
        final Object shared = new Object();
        final Object failure = new Object();
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Object(), new FailingStyle(failure), null, null, false, false) {
            @Override
            public void setAppendStatics(final boolean appendStatics) {
                assertThrows(IllegalStateException.class, () -> append(new Object[] { shared, failure }));
            }
        };
        final String result = builder.append("retry", shared).toString();
        assertTrue(result.contains("retry=" + identityDetailPrefix(shared)), result);
        assertOnlyOrphanRegistered();
    }

    @ParameterizedTest(name = "complete={0}")
    @ValueSource(booleans = { false, true })
    void testReflectionConstructorSetterFailuresPreserveDirectOutput(final boolean complete) {
        final Object shared = new Object();
        assertDirectTraversalPreserved(shared, (buffer, root) -> {
            final ToStringStyle style = complete ? new RecursiveToStringStyle() : new FailingStyle(shared);
            assertThrows(IllegalStateException.class, () -> new ReflectionToStringBuilder(root, style, buffer, null, false, false) {
                @Override
                public void setAppendStatics(final boolean appendStatics) {
                    append(shared);
                    if (complete) {
                        setIncludeFieldNames("id").setExcludeFieldNames("id").toString();
                    }
                }
            });
        });
    }

    @Test
    void testReflectionConstructorSetterHandlesCompletionFailure() {
        final Object root = new Object();
        try {
            new ReflectionToStringBuilder(root, ToStringStyle.DEFAULT_STYLE, null, null, false, false) {
                @Override
                public void setAppendStatics(final boolean appendStatics) {
                    setIncludeFieldNames("id").setExcludeFieldNames("id");
                    assertThrows(IllegalStateException.class, this::toString);
                }
            };
            assertOnlyOrphanRegistered();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest(name = "failAfterCompletion={0}")
    @ValueSource(booleans = { false, true })
    void testReflectionConstructorSetterReleasesCompletedBuffer(final boolean failAfterCompletion) {
        final Object root = new Object();
        final StringBuffer buffer = new StringBuffer();
        final ToStringStyle style = new RecursiveToStringStyle();
        style.appendStart(buffer, root);
        final Runnable construct = () -> new ReflectionToStringBuilder(root, style, buffer, null, false, false) {
            @Override
            public void setAppendStatics(final boolean appendStatics) {
                toString();
                if (failAfterCompletion) {
                    throw new IllegalStateException("Already completed");
                }
            }
        };
        if (failAfterCompletion) {
            assertThrows(IllegalStateException.class, construct::run);
        } else {
            construct.run();
        }
        assertOnlyOrphanRegistered();
        assertNoVisitedObjects();
    }

    @Test
    void testReflectionFailureReleasesTraversal() {
        final Object failure = new Object();
        final Object[] root = { new Object(), failure };
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(root, new FailingStyle(failure));
        try {
            assertThrows(IllegalStateException.class, builder::toString);
            assertOnlyOrphanRegistered();
            assertNoVisitedObjects();
            assertNull(builderVisited(builder));
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @ParameterizedTest
    @MethodSource("registryRemovals")
    void testRegistryRemovalBeforeFailedBuild(final BiConsumer<Map<Object, Object>, Object> remove) {
        remove.accept(ToStringStyle.getRegistry(), orphan);
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(orphan);
        builder.setIncludeFieldNames("value").setExcludeFieldNames("value");
        assertThrows(IllegalStateException.class, builder::toString);
        assertTrue(ToStringStyle.getRegistry().isEmpty());
    }

    @Test
    void testShallowBuilderDoesNotAllocateVisitedMap() {
        final ToStringBuilder builder = new ToStringBuilder(new Object());
        builder.append(new Object());
        assertNull(builderVisited(builder));
        builder.toString();
        assertNoVisitedObjects();
    }

    @ParameterizedTest(name = "{0}, otherFirst={1}, afterCleanup={2}, register={3}")
    @MethodSource("interleavedBuilders")
    void testSharedRootSurvivesFailedCompletion(final BiFunction<Object, ToStringStyle, ToStringBuilder> factory, final boolean otherFirst,
            final boolean afterCleanup, final boolean register) {
        final Object root = new Object();
        final StandardToStringStyle style = new StandardToStringStyle() {

            private static final long serialVersionUID = 1L;

            @Override
            public void appendEnd(final StringBuffer buffer, final Object object) {
                if (afterCleanup) {
                    super.appendEnd(buffer, object);
                }
                throw new IllegalStateException("Cannot complete output");
            }
        };
        style.setUseClassName(register);
        style.setUseIdentityHashCode(register);
        final ToStringBuilder first = otherFirst ? new ToStringBuilder(root) : null;
        final ToStringBuilder failing = factory.apply(root, style);
        final ToStringBuilder other = otherFirst ? first : new ToStringBuilder(root);
        try {
            assertThrows(IllegalStateException.class, failing::toString);
            assertTrue(ToStringStyle.isRegistered(root));
            other.toString();
            assertOnlyOrphanRegistered();
        } finally {
            ToStringStyle.unregister(root);
        }
    }

    @Test
    void testValidationFailureReleasesEarlierAppends() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Object(), new RecursiveToStringStyle());
        builder.append(new Object());
        builder.setIncludeFieldNames("value").setExcludeFieldNames("value");
        assertThrows(IllegalStateException.class, builder::toString);
        assertOnlyOrphanRegistered();
        assertNoVisitedObjects();
        assertNull(builderVisited(builder));
    }

    @ParameterizedTest
    @MethodSource("styles")
    void testVisitedObjectsUseIdentityWithoutCallingObjectMethods(final ToStringStyle style) {
        final Object first = new IdentityOnly();
        final Object second = new IdentityOnly();
        final String result = new ToStringBuilder(new Object(), style).append(new Object[] { first, second, first }).toString();
        assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(first)));
        assertEquals(1, StringUtils.countMatches(result, identityDetailPrefix(second)));
        assertNoVisitedObjects();
    }
}
