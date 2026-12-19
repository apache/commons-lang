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

import java.util.function.BiConsumer;
import java.util.function.Function;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Named;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Test case for ToStringStyle.
 */
class ToStringStyleTest extends AbstractLangTest {

    /**
     * An object used to test {@link ToStringStyle}.
     */
    static class Person {

        /**
         * Test String field.
         */
        String name;

        /**
         * Test integer field.
         */
        int age;

        /**
         * Test boolean field.
         */
        boolean smoker;
    }

    private static final class ToStringStyleImpl extends ToStringStyle {
        private static final long serialVersionUID = 1L;

    }

    /**
     * Supplies the string properties whose setters convert {@code null} to an empty string.
     *
     * @return the named setters and their corresponding getters.
     */
    static Stream<Arguments> stringProperties() {
        return Stream.of(
                stringProperty("setArrayEnd", ToStringStyle::setArrayEnd, ToStringStyle::getArrayEnd),
                stringProperty("setArraySeparator", ToStringStyle::setArraySeparator, ToStringStyle::getArraySeparator),
                stringProperty("setArrayStart", ToStringStyle::setArrayStart, ToStringStyle::getArrayStart),
                stringProperty("setContentEnd", ToStringStyle::setContentEnd, ToStringStyle::getContentEnd),
                stringProperty("setContentStart", ToStringStyle::setContentStart, ToStringStyle::getContentStart),
                stringProperty("setFieldNameValueSeparator", ToStringStyle::setFieldNameValueSeparator, ToStringStyle::getFieldNameValueSeparator),
                stringProperty("setFieldSeparator", ToStringStyle::setFieldSeparator, ToStringStyle::getFieldSeparator),
                stringProperty("setNullText", ToStringStyle::setNullText, ToStringStyle::getNullText),
                stringProperty("setSizeEndText", ToStringStyle::setSizeEndText, ToStringStyle::getSizeEndText),
                stringProperty("setSizeStartText", ToStringStyle::setSizeStartText, ToStringStyle::getSizeStartText),
                stringProperty("setSummaryObjectEndText", ToStringStyle::setSummaryObjectEndText, ToStringStyle::getSummaryObjectEndText),
                stringProperty("setSummaryObjectStartText", ToStringStyle::setSummaryObjectStartText, ToStringStyle::getSummaryObjectStartText));
    }

    /**
     * Pairs a named string setter with its getter.
     *
     * @param setterName the setter name to display in the test results.
     * @param setter the property setter.
     * @param getter the property getter.
     * @return the arguments for one property.
     */
    private static Arguments stringProperty(final String setterName, final BiConsumer<ToStringStyle, String> setter,
            final Function<ToStringStyle, String> getter) {
        return Arguments.of(Named.of(setterName, setter), getter);
    }

    @Test
    void testArrayFormattingOverrides() {
        final ToStringStyle style = new ToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendDetail(final StringBuffer buffer, final String fieldName, final int[] array) {
                buffer.append("detail");
            }

            @Override
            protected void appendInternal(final StringBuffer buffer, final String fieldName, final Object value, final boolean detail) {
                buffer.append("object");
            }

            @Override
            protected void appendSummary(final StringBuffer buffer, final String fieldName, final int[] array) {
                buffer.append("summary");
            }
        };
        style.setDefaultFullDetail(false);
        final StringBuffer buffer = new StringBuffer();
        final int[] array = { 1 };
        style.append(buffer, "a", array, true);
        style.append(buffer, "b", array, false);
        style.append(buffer, "c", array, null);
        style.append(buffer, "d", (int[]) null, true);
        style.append(buffer, "e", (Object) array, true);
        style.append(buffer, "f", new Object[] { "value" }, true);
        assertEquals("a=detail,b=summary,c=summary,d=<null>,e=object,f={object},", buffer.toString());
    }

    @Test
    void testNestedArraySummaries() {
        final ToStringStyle style = new ToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendSummary(final StringBuffer buffer, final String fieldName, final int[] array) {
                buffer.append("ints=").append(array.length);
            }
        };
        style.setArrayContentDetail(false);
        final Object[] arrays = { new boolean[1], new byte[2], new char[3], new double[4], new float[5], new int[6], new long[7], new short[8], new String[9] };
        final StringBuffer buffer = new StringBuffer();
        style.append(buffer, "arrays", arrays, true);
        assertEquals("arrays={<size=1>,<size=2>,<size=3>,<size=4>,<size=5>,ints=6,<size=7>,<size=8>,<size=9>},", buffer.toString());
    }

    @Test
    void testPrimitiveArrayElementFormatting() {
        final ToStringStyle style = new ToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendDetail(final StringBuffer buffer, final String fieldName, final short value) {
                buffer.append(fieldName).append(value);
                setArraySeparator(value == 1 ? "|" : "/");
            }
        };
        style.setArrayStart("[");
        style.setArrayEnd("]");
        final StringBuffer buffer = new StringBuffer();
        style.appendDetail(buffer, "s", new short[0]);
        style.appendDetail(buffer, "s", new short[] { 1, 2, 3 });
        assertEquals("[][s1|s2/s3]", buffer.toString());
    }

    @ParameterizedTest(name = "useAppendDetail={0}")
    @ValueSource(booleans = { false, true })
    void testReflectionArrayDelegatesToExplicitAppend(final boolean useAppendDetail) {
        final ToStringStyle style = new ToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void reflectionAppendArrayDetail(final StringBuffer buffer, final String fieldName, final Object array) {
                if (useAppendDetail) {
                    appendDetail(buffer, fieldName, (Object[]) array);
                } else {
                    append(buffer, fieldName, (Object[]) array, Boolean.TRUE);
                }
            }
        };
        style.setUseClassName(false);
        style.setUseIdentityHashCode(false);
        final Object[] array = { "value" };
        assertEquals("[{value}]", ToStringBuilder.reflectionToString(array, style));
        array[0] = array;
        assertEquals("[{" + AbstractBuilderTest.expectedIdentity(array) + "}]", ToStringBuilder.reflectionToString(array, style));
    }

    @Test
    void testReflectionArrayFormattingOverrides() {
        final ToStringStyle style = new ToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendDetail(final StringBuffer buffer, final String fieldName, final Object[] array) {
                buffer.append("explicit(");
                reflectionAppendArrayDetail(buffer, fieldName, array);
                buffer.append(')');
            }

            @Override
            protected void reflectionAppendArrayDetail(final StringBuffer buffer, final String fieldName, final Object array) {
                buffer.append("reflected");
                super.reflectionAppendArrayDetail(buffer, fieldName, array);
            }
        };
        style.setUseClassName(false);
        style.setUseIdentityHashCode(false);
        final Object[] array = { "value" };
        assertEquals("[reflected{value}]", ToStringBuilder.reflectionToString(array, style));
        assertEquals("[explicit(reflected{value})]", new ToStringBuilder(new Object(), style).append(array).build());
        assertEquals("[reflected{42}]", ToStringBuilder.reflectionToString(new int[] { 42 }, style));
    }

    @ParameterizedTest(name = "{0}(null)")
    @MethodSource("stringProperties")
    void testStringSetterConvertsNullToEmpty(final BiConsumer<ToStringStyle, String> setter, final Function<ToStringStyle, String> getter) {
        final ToStringStyle style = new ToStringStyleImpl();
        setter.accept(style, null);
        assertEquals("", getter.apply(style));
    }
}
