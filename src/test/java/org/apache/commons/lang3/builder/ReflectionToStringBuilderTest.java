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

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests {@link ReflectionToStringBuilder}.
 */
class ReflectionToStringBuilderTest extends AbstractLangTest {

    private static final class Graph {

        final List<Object> items = new ArrayList<>();

        Graph() {
            for (int i = 0; i < 999; i++) {
                items.add(new Object());
            }
        }
    }

    /**
     * Holds a string for reflection-based JSON tests.
     */
    private static final class JsonValue {

        /**
         * The string to include in the JSON output.
         */
        private final String value;

        /**
         * Constructs a fixture containing the given string.
         *
         * @param value the string to include in the JSON output.
         */
        JsonValue(final String value) {
            this.value = value;
        }
    }

    /**
     * Only the combined field should trigger the modifier settings.
     */
    static final class ModifierFields {
        public static final transient int combined = 1;
        public static final transient int with$separator = 2;
        public final int value = 3;
    }

    @Test
    void testConstructorWithNullObject() {
        assertEquals("<null>", new ReflectionToStringBuilder(null, ToStringStyle.DEFAULT_STYLE, new StringBuffer()).toString());
    }

    @Test
    void testFieldNamesAreSortedCopies() {
        final String[] include = { "value", null, "a", "value" };
        final String[] exclude = { "z", "b", null };
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new JsonValue(null), ToStringStyle.JSON_STYLE)
                .setIncludeFieldNames(include).setExcludeFieldNames(exclude);
        assertArrayEquals(new String[] { "value", null, "a", "value" }, include);
        assertArrayEquals(new String[] { "z", "b", null }, exclude);
        include[0] = "changed";
        exclude[0] = "value";
        assertArrayEquals(new String[] { "a", "value", "value" }, builder.getIncludeFieldNames());
        assertArrayEquals(new String[] { "b", "z" }, builder.getExcludeFieldNames());
        assertEquals("{\"value\":null}", builder.toString());
    }

    @Test
    void testJsonStyleUnicodeString() {
        assertEquals("{\"value\":\"\\u6D4B\\u8BD5\"}",
                ReflectionToStringBuilder.toString(new JsonValue("\u6D4B\u8BD5"), ToStringStyle.JSON_STYLE));
    }

    @Test
    void testJsonStyleUnicodeStringWithEscapedCharacters() {
        final JsonValue object = new JsonValue("\u6D4B\u8BD5 \"\\\n\r\t\b\f");
        final String expected = "{\"value\":\"\\u6D4B\\u8BD5 \\\"\\\\\\n\\r\\t\\b\\f\"}";
        assertEquals(expected, ReflectionToStringBuilder.toString(object, ToStringStyle.JSON_STYLE));
    }

    @Test
    void testJsonStyleUnicodeSupplementaryCharacter() {
        assertEquals("{\"value\":\"\\uD83D\\uDE00\"}",
                ReflectionToStringBuilder.toString(new JsonValue("\uD83D\uDE00"), ToStringStyle.JSON_STYLE));
    }

    @ParameterizedTest
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testModifierChecksShortCircuit(final boolean includeTransients, final boolean includeStatics) {
        final List<String> calls = new ArrayList<>();
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new ModifierFields(), ToStringStyle.NO_CLASS_NAME_STYLE) {
            @Override
            public boolean isAppendStatics() {
                calls.add("statics");
                return includeStatics;
            }

            @Override
            public boolean isAppendTransients() {
                calls.add("transients");
                return includeTransients;
            }
        };
        assertEquals(includeTransients && includeStatics ? "[combined=1,value=3]" : "[value=3]", builder.build());
        assertEquals(includeTransients ? Arrays.asList("transients", "statics") : Collections.singletonList("transients"), calls);
    }

    @Test
    void testNullFieldNamesClearFilters() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new JsonValue(null), ToStringStyle.JSON_STYLE);
        assertNull(builder.getIncludeFieldNames());
        assertNull(builder.getExcludeFieldNames());
        builder.setIncludeFieldNames("other").setExcludeFieldNames("value");
        builder.setIncludeFieldNames((String[]) null).setExcludeFieldNames((String[]) null);
        assertNull(builder.getIncludeFieldNames());
        assertNull(builder.getExcludeFieldNames());
        assertEquals("{\"value\":null}", builder.toString());
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testUpToClassCheckedAfterAppendingFields(final boolean stopAtNumber) {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(Integer.valueOf(1), ToStringStyle.NO_CLASS_NAME_STYLE) {
            @Override
            protected void appendFieldsIn(final Class<?> clazz) {
                append(clazz.getSimpleName());
                if (stopAtNumber && clazz == Number.class) {
                    setUpToClass(clazz);
                }
            }

            @Override
            public Class<?> getUpToClass() {
                append("limit");
                return super.getUpToClass();
            }
        };
        assertEquals(stopAtNumber ? "[Integer,limit,Number,limit]" : "[Integer,limit,Number,limit,Object]", builder.build());
    }

    @Test
    void testVisitedIsClearedAfterToStringWhenAnotherBuilderWasNeverStringified() {
        final Object orphanRoot = new Graph();
        // Constructing registers the root, but toString() is never called, so the root is never unregistered.
        new ReflectionToStringBuilder(orphanRoot, new RecursiveToStringStyle());
        try {
            for (int i = 0; i < 10; i++) {
                new ReflectionToStringBuilder(new Graph(), new RecursiveToStringStyle()).toString();
            }
            assertNull(ToStringStyle.getActiveTraversal(), "The traversal must end once a top-level toString() completes");
            assertEquals(1, ToStringStyle.getRegistry().size(), "REGISTRY must not be empty");
        } finally {
            ToStringStyle.unregister(orphanRoot);
        }
    }

    @Test
    void testVisitedIsEmptyAfterPlainToString() {
        new ReflectionToStringBuilder(new Graph(), new RecursiveToStringStyle()).toString();
        assertTrue(ToStringStyle.getRegistry().isEmpty());
        assertNull(ToStringStyle.getActiveTraversal());
    }

}
