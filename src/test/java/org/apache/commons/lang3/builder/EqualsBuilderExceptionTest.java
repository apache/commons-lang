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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Collections;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.reflect.testbed.PublicChild;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Distinguishes exceptions thrown by comparisons from differences between a superclass and a subclass.
 */
class EqualsBuilderExceptionTest extends AbstractLangTest {

    /**
     * Adds one field that is compared by default, even when its value is null.
     */
    public static final class Child extends Row {
        public Object extra;

        Child(final Object value) {
            super(value);
        }
    }

    /**
     * Adds fields subject to the equality builder's filters.
     */
    public static final class Filtered extends Row {
        @EqualsExclude
        public final int excluded = 1;
        private final ThrowingValue hidden = new ThrowingValue();
        public final transient int temporary = 3;

        Filtered(final Object value) {
            super(value);
        }
    }

    /**
     * Holds a field readable with either access setting.
     */
    public static class Row {
        public final Object value;

        Row(final Object value) {
            this.value = value;
        }
    }

    /**
     * Fails when compared, preserving the exception instance for the caller to check.
     */
    private static final class ThrowingValue {
        private final IllegalArgumentException failure;

        ThrowingValue() {
            this(new IllegalArgumentException());
        }

        ThrowingValue(final IllegalArgumentException failure) {
            this.failure = failure;
        }

        @Override
        public boolean equals(final Object other) {
            throw failure;
        }

        @Override
        public int hashCode() {
            return 0;
        }
    }

    /**
     * Builds a chain long enough to fill the cycle guard's array.
     *
     * @param leaf the value at the end of the chain.
     * @return the first row.
     */
    private static Row chain(final Object leaf) {
        Row row = new Row(leaf);
        for (int i = 1; i < CycleGuard.LEVELS; i++) {
            row = new Row(row);
        }
        return row;
    }

    @AfterEach
    void checkCycleGuard() {
        assertEquals(0, EqualsBuilder.getCycleGuard().countReferences());
    }

    @Test
    void testAccessSettingFailure() {
        final IllegalArgumentException failure = new IllegalArgumentException();
        final EqualsBuilder builder = new EqualsBuilder() {
            @Override
            protected boolean isForceAccessible() {
                throw failure;
            }
        };
        assertSame(failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(new Row(1), new Row(2))));
        assertSame(failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(new Row(1), new Child(1))));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testArrayComparisonFailure(final boolean forceAccessible) {
        final ThrowingValue value = new ThrowingValue(new NumberFormatException());
        final Object[] left = { "same", new Object[] { value } };
        final Object[] right = { "same", new Object[] { new ThrowingValue() } };
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(forceAccessible).get();
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(left, right)));
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(new Row(left), new Row(right))));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testBypassComparisonFailure(final boolean forceAccessible) {
        final ThrowingValue left = new ThrowingValue();
        final ThrowingValue right = new ThrowingValue();
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(forceAccessible).get()
                .setBypassReflectionClasses(Collections.singletonList(ThrowingValue.class));
        assertSame(left.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(left, right)));
        assertSame(right.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(right, left)));
        builder.setTestRecursive(true);
        assertSame(left.failure, assertThrows(IllegalArgumentException.class, () -> builder.append(new Row(left), new Row(right))));
    }

    @Test
    void testBypassOnRightUsesLeftEquals() {
        final ThrowingValue left = new ThrowingValue();
        final Object right = new Object();
        final EqualsBuilder builder = new EqualsBuilder().setBypassReflectionClasses(Collections.singletonList(Object.class));
        assertSame(left.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(left, right)));
        assertFalse(builder.reflectionAppend(right, left).isEquals());
    }

    @Test
    void testFilteredSubclassFields() {
        final Row parent = new Row(1);
        final Filtered child = new Filtered(1);
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(false).get();
        assertTrue(builder.reflectionAppend(parent, child).isEquals());
        assertTrue(builder.reflectionAppend(child, parent).isEquals());
        assertFalse(builder.setTestTransients(true).reflectionAppend(parent, child).isEquals());
        builder.reset();
        assertFalse(builder.reflectionAppend(child, parent).isEquals());
        final EqualsBuilder forced = EqualsBuilder.builder().setForceAccessible(true).get();
        assertFalse(forced.reflectionAppend(parent, child).isEquals());
        forced.reset();
        assertFalse(forced.reflectionAppend(child, parent).isEquals());
    }

    @Test
    void testInaccessibleSubclassFields() {
        // The inherited public field is declared by a package-private class in a different package.
        final Object parent = new Object();
        final PublicChild child = new PublicChild();
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(false).get();
        assertTrue(builder.reflectionAppend(parent, child).isEquals());
        assertTrue(builder.reflectionAppend(child, parent).isEquals());
        final EqualsBuilder forced = EqualsBuilder.builder().setForceAccessible(true).get();
        assertFalse(forced.reflectionAppend(parent, child).isEquals());
        forced.reset();
        assertFalse(forced.reflectionAppend(child, parent).isEquals());
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testInheritedComparisonFailure(final boolean forceAccessible) {
        final ThrowingValue value = new ThrowingValue();
        final Row parent = new Row(value);
        final Child child = new Child(new ThrowingValue());
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(forceAccessible).get().setExcludeFields("extra");
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(parent, child)));
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(new Child(value), child)));
        assertTrue(builder.setReflectUpToClass(Child.class).reflectionAppend(parent, child).isEquals());
        assertTrue(builder.setReflectUpToClass(null).setExcludeFields("value").reflectionAppend(new Child(value), child).isEquals());
    }

    @Test
    void testNullBypassListComparesFields() {
        final ThrowingValue value = new ThrowingValue();
        final Row left = new Row(value);
        final Row right = new Row(new ThrowingValue());
        final EqualsBuilder builder = new EqualsBuilder().setBypassReflectionClasses(null);
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(left, right)));
    }

    @Test
    void testPrivateFieldComparisonFailure() {
        final Filtered left = new Filtered(1);
        final Filtered right = new Filtered(1);
        assertTrue(EqualsBuilder.builder().setForceAccessible(false).get().reflectionAppend(left, right).isEquals());
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(true).get();
        assertSame(left.hidden.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(left, right)));
        assertTrue(builder.setExcludeFields("hidden").reflectionAppend(left, right).isEquals());
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testRecursiveFailureAndRetry(final boolean forceAccessible) {
        final ThrowingValue value = new ThrowingValue();
        final Object[] left = { null, value };
        final Object[] right = { null, new ThrowingValue() };
        // Traverse enough field pairs to use the cycle guard's map, then follow the back reference before the failing comparison.
        final Row a = chain(left);
        final Row b = chain(right);
        left[0] = a;
        right[0] = b;
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(forceAccessible).get().setTestRecursive(true)
                .setBypassReflectionClasses(Collections.singletonList(ThrowingValue.class));
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> builder.reflectionAppend(a, b)));
        assertEquals(0, EqualsBuilder.getCycleGuard().countReferences());
        right[1] = value;
        assertTrue(builder.reflectionAppend(a, b).isEquals());
        right[1] = null;
        assertFalse(builder.reflectionAppend(a, b).isEquals());
    }

    @Test
    void testReflectionEqualsOverloads() {
        final ThrowingValue value = new ThrowingValue();
        final Row left = new Row(value);
        final Row right = new Row(new ThrowingValue());
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> EqualsBuilder.reflectionEquals(left, right)));
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> EqualsBuilder.reflectionEquals(left, right, false)));
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> EqualsBuilder.reflectionEquals(left, right, true, Row.class)));
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> EqualsBuilder.reflectionEquals(left, right, false, null, false)));
        assertSame(value.failure, assertThrows(IllegalArgumentException.class, () -> EqualsBuilder.reflectionEquals(left, right, Collections.emptyList())));
        assertTrue(EqualsBuilder.reflectionEquals(left, right, "value"));
        assertTrue(EqualsBuilder.reflectionEquals(left, left));
        assertTrue(EqualsBuilder.reflectionEquals(left, new Row(value)));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testSubclassDifferencePrecedesInheritedComparison(final boolean forceAccessible) {
        final Row parent = new Row(new ThrowingValue());
        final Child child = new Child(new ThrowingValue());
        final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(forceAccessible).get();
        assertFalse(builder.reflectionAppend(parent, child).isEquals());
        builder.reset();
        assertFalse(builder.reflectionAppend(child, parent).isEquals());
        assertFalse(builder.reflectionAppend(parent, new Row(1)).isEquals());
    }
}
