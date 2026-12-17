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

import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests how {@link ReflectionToStringBuilder} handles null and inaccessible fields.
 */
class ReflectionToStringBuilderExcludeNullValuesTest extends AbstractBuilderTest {

    static class TestFixture {

        /**
         * Checks whether the output includes a field, treating inaccessible values as null.
         */
        private static void assertField(final String name, final Object value, final boolean excludeNullValues, final String actual) {
            final boolean hasValue = isForceAccessible() && value != null;
            assertEquals(!excludeNullValues || hasValue, actual.contains(name), () -> name + " in " + actual);
        }

        private final Integer testIntegerField;
        private final String testStringField;

        TestFixture(final Integer integer, final String string) {
            this.testIntegerField = integer;
            this.testStringField = string;
        }

        /**
         * Reads the option before rendering, then lets {@code toString()} unregister the fixture before any assertions run.
         */
        void assertFields(final boolean excludeNullValues, final ReflectionToStringBuilder builder) {
            final boolean actualExcludeNullValues = builder.isExcludeNullValues();
            final String actual = builder.toString();
            assertEquals(excludeNullValues, actualExcludeNullValues);
            assertFields(excludeNullValues, actual);
        }

        /**
         * Checks both field names independently of the output order.
         */
        void assertFields(final boolean excludeNullValues, final String actual) {
            assertField("testIntegerField", testIntegerField, excludeNullValues, actual);
            assertField("testStringField", testStringField, excludeNullValues, actual);
        }
    }

    /**
     * Supplies all four combinations of field values with null exclusion both disabled and enabled.
     */
    static Stream<Arguments> fieldValues() {
        return Stream.of(false, true).flatMap(excludeNullValues -> Stream.of(
                Arguments.of(0, "str", excludeNullValues),
                Arguments.of(null, "str", excludeNullValues),
                Arguments.of(0, null, excludeNullValues),
                Arguments.of(null, null, excludeNullValues)));
    }

    @ParameterizedTest
    @MethodSource("fieldValues")
    void testConstructor(final Integer integer, final String string, final boolean excludeNullValues) {
        final TestFixture fixture = new TestFixture(integer, string);
        fixture.assertFields(excludeNullValues, new ReflectionToStringBuilder(fixture, null, null, null, false, false, excludeNullValues));
    }

    @Test
    void testConstructorsIncludeNullValuesByDefault() {
        final TestFixture fixture = new TestFixture(null, null);
        fixture.assertFields(false, new ReflectionToStringBuilder(fixture));
        fixture.assertFields(false, new ReflectionToStringBuilder(fixture, null));
        fixture.assertFields(false, new ReflectionToStringBuilder(fixture, null, null));
        fixture.assertFields(false, new ReflectionToStringBuilder(fixture, null, null, null, false, false));
    }

    @ParameterizedTest
    @MethodSource("fieldValues")
    void testSetExcludeNullValues(final Integer integer, final String string, final boolean excludeNullValues) {
        final TestFixture fixture = new TestFixture(integer, string);
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(fixture, null, null, null, false, false, !excludeNullValues);
        builder.setExcludeNullValues(excludeNullValues);
        fixture.assertFields(excludeNullValues, builder);

        final ReflectionToStringBuilder defaultBuilder = new ReflectionToStringBuilder(fixture);
        defaultBuilder.setExcludeNullValues(excludeNullValues);
        fixture.assertFields(excludeNullValues, defaultBuilder);
    }

    @ParameterizedTest
    @MethodSource("fieldValues")
    void testStaticToString(final Integer integer, final String string, final boolean excludeNullValues) {
        final TestFixture fixture = new TestFixture(integer, string);
        fixture.assertFields(excludeNullValues, ReflectionToStringBuilder.toString(fixture, null, false, false, excludeNullValues, null));
    }
}
