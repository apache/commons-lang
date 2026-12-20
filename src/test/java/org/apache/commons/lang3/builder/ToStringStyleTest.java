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
import org.apache.commons.lang3.Strings;
import org.junit.jupiter.api.Named;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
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
        final String name;

        /**
         * Test integer field.
         */
        final int age;

        /**
         * Test boolean field.
         */
        final boolean smoker;

        /**
         * Creates a person for the style tests.
         *
         * @param name the person's name.
         * @param age the person's age.
         * @param smoker whether the person smokes.
         */
        Person(final String name, final int age, final boolean smoker) {
            this.name = name;
            this.age = age;
            this.smoker = smoker;
        }
    }

    private static final class ToStringStyleImpl extends ToStringStyle {
        private static final long serialVersionUID = 1L;

    }

    /**
     * Supplies array class names with and without an identity hash code.
     *
     * @return the style and array for each prefix.
     */
    static Stream<Arguments> arrayClassNames() {
        final StandardToStringStyle fullName = classNameStyle(false, false);
        return Stream.of(
                Arguments.of(ToStringStyle.DEFAULT_STYLE, new int[0]),
                Arguments.of(ToStringStyle.SHORT_PREFIX_STYLE, new int[0]),
                Arguments.of(ToStringStyle.MULTI_LINE_STYLE, new String[0][]),
                Arguments.of(fullName, new int[0][]),
                Arguments.of(fullName, new String[0][]),
                Arguments.of(classNameStyle(true, true), new String[0][]),
                Arguments.of(ToStringStyle.SHORT_PREFIX_STYLE, new String[0][]));
    }

    /**
     * Compares appending a formatted object with appending its fields directly.
     *
     * @param source the object whose formatted fields are copied.
     * @param style the style used for both objects.
     * @param value the first field value.
     */
    private static void assertAppendToString(final Object source, final ToStringStyle style, final String value) {
        final Object base = new Object();
        final String empty = new ToStringBuilder(source, style).toString();
        final String first = new ToStringBuilder(source, style).append("a", value).toString();
        final String second = new ToStringBuilder(source, style).append("b", 2).toString();
        final String both = new ToStringBuilder(base, style).append("a", value).append("b", 2).toString();
        assertEquals(new ToStringBuilder(base, style).append("a", value).toString(), new ToStringBuilder(base, style).appendSuper(first).toString());
        assertEquals(both, new ToStringBuilder(base, style).appendToString(first).append("b", 2).toString());
        assertEquals(both, new ToStringBuilder(base, style).append("a", value).appendSuper(second).toString());
        assertEquals(both, new ToStringBuilder(base, style).append("a", value).appendToString(empty).append("b", 2).toString());
    }

    /**
     * Supplies values whose brackets could be mistaken for part of an array class name.
     *
     * @return the style and value to preserve.
     */
    static Stream<Arguments> bracketedValues() {
        final StandardToStringStyle shortName = classNameStyle(true, true);
        final StandardToStringStyle bracketEnd = classNameStyle(true, false);
        bracketEnd.setContentEnd("[]");
        return Stream.of(
                Arguments.of(ToStringStyle.DEFAULT_STYLE, "][nested]"),
                Arguments.of(ToStringStyle.DEFAULT_STYLE, "I[nested]"),
                Arguments.of(ToStringStyle.NO_CLASS_NAME_STYLE, "I[nested]"),
                Arguments.of(classNameStyle(false, false), "I[nested]"),
                Arguments.of(shortName, "]@home"),
                Arguments.of(shortName, "]@abc[nested]"),
                Arguments.of(bracketEnd, "]"));
    }

    /**
     * Creates a style for testing class name prefixes.
     *
     * @param shortName whether to use the short class name.
     * @param identity whether to include the identity hash code.
     * @return the configured style.
     */
    private static StandardToStringStyle classNameStyle(final boolean shortName, final boolean identity) {
        final StandardToStringStyle style = new StandardToStringStyle();
        style.setUseShortClassName(shortName);
        style.setUseIdentityHashCode(identity);
        return style;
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

    @ParameterizedTest
    @MethodSource("arrayClassNames")
    void testAppendToStringArrayClassName(final ToStringStyle style, final Object array) {
        assertAppendToString(array, style, "[nested]");
    }

    @ParameterizedTest
    @CsvSource({ "false, true, [[", "false, false, [I", "true, true, ][", "true, false, [][]" })
    void testAppendToStringArrayClassNameCustomDelimiter(final boolean shortName, final boolean identity, final String opening) {
        final StandardToStringStyle style = classNameStyle(shortName, identity);
        style.setContentStart(opening);
        style.setContentEnd("]]");
        assertAppendToString(new int[0][], style, "[nested]");
    }

    @ParameterizedTest
    @CsvSource({ "true, 'prefix: '", "false, 'prefix: '", "true, 'user@example.com: '" })
    void testAppendToStringArrayClassNameWithPrefix(final boolean identity, final String prefix) {
        final StandardToStringStyle style = classNameStyle(false, identity);
        final Object base = new Object();
        final String source = new ToStringBuilder(new int[0], style, new StringBuffer(prefix)).append("a", 1).toString();
        final String expected = new ToStringBuilder(base, style).append("a", 1).toString();
        assertEquals(expected, new ToStringBuilder(base, style).appendToString(source).toString());
    }

    @ParameterizedTest
    @MethodSource("bracketedValues")
    void testAppendToStringBracketsInValue(final ToStringStyle style, final String value) {
        final Object base = new Object();
        final String source = new ToStringBuilder(base, style).append(value).toString();
        assertEquals(source, new ToStringBuilder(base, style).appendSuper(source).toString());
        assertEquals(source, new ToStringBuilder(base, style).appendToString(source).toString());
    }

    @ParameterizedTest(name = "leading separator=''{0}''")
    @ValueSource(strings = { ",", " " })
    void testAppendToStringConditionalFieldSeparator(final String leadingSeparator) {
        final StandardToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendFieldSeparator(final StringBuffer buffer) {
                if (Strings.CS.endsWith(buffer, getContentStart())) {
                    buffer.append(leadingSeparator);
                } else if (!Strings.CS.endsWith(buffer, getFieldSeparator())) {
                    super.appendFieldSeparator(buffer);
                }
            }
        };
        style.setFieldSeparatorAtStart(true);
        style.setFieldSeparatorAtEnd(true);
        assertAppendToString(new Object(), style, "value");
        final StringBuffer buffer = new StringBuffer("a=1,");
        style.appendToString(buffer, new ToStringBuilder(new Object(), style).append("b", 2).toString());
        assertEquals("a=1,b=2,", buffer.toString());
    }

    @ParameterizedTest(name = "atStart={0}, wrap every {1} separators")
    @CsvSource({ "true, 2", "false, 3" })
    void testAppendToStringCountingFieldSeparator(final boolean atStart, final int interval) {
        final StandardToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            private int count;

            @Override
            protected void appendFieldSeparator(final StringBuffer buffer) {
                super.appendFieldSeparator(buffer);
                if (++count % interval == 0) {
                    buffer.append('\n');
                }
            }

            @Override
            public void appendStart(final StringBuffer buffer, final Object object) {
                count = 0;
                super.appendStart(buffer, object);
            }
        };
        style.setFieldSeparatorAtStart(atStart);
        style.setFieldSeparatorAtEnd(true);
        final Object base = new Object();
        final String fields = new ToStringBuilder(base, style).append("a", 1).append("b", 2).append("c", 3).toString();
        assertEquals(fields, new ToStringBuilder(base, style).appendSuper(fields).toString());
    }

    @ParameterizedTest(name = "atStart={0}, configured={1}, written={2}")
    @CsvSource(delimiter = ';', value = { "false; ,; ,", "true; ,; ,", "false; ,; ' | '", "true; ,; ' | '", "true; ,; |,", "true; ::; :", "true; ,; ''" })
    void testAppendToStringCustomFieldSeparator(final boolean atStart, final String configured, final String written) {
        final StandardToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendFieldSeparator(final StringBuffer buffer) {
                buffer.append(written);
            }
        };
        style.setFieldSeparator(configured);
        style.setFieldSeparatorAtStart(atStart);
        style.setFieldSeparatorAtEnd(true);
        assertAppendToString(new Object(), style, "value" + configured);
        // A missing separator must still be supplied by the override.
        final Object base = new Object();
        final String first = "[" + (atStart ? written : "") + "a=1]";
        final String both = new ToStringBuilder(base, style).append("a", 1).append("b", 2).toString();
        assertEquals(both, new ToStringBuilder(base, style).appendSuper(first).append("b", 2).toString());
        if (atStart) {
            final StringBuffer buffer = new StringBuffer("a=1");
            style.appendToString(buffer, new ToStringBuilder(base, style).append("b", 2).toString());
            assertEquals("a=1" + written + "b=2" + written, buffer.toString());
        }
    }

    @ParameterizedTest(name = "atStart={0}, atEnd={1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testAppendToStringFieldSeparators(final boolean atStart, final boolean atEnd) {
        final StandardToStringStyle style = new StandardToStringStyle();
        style.setFieldSeparator("::");
        style.setFieldSeparatorAtStart(atStart);
        style.setFieldSeparatorAtEnd(atEnd);
        assertAppendToString(new Object(), style, "value");
    }

    @Test
    void testAppendToStringFieldValueEndingInSeparator() {
        final StringBuffer buffer = new StringBuffer();
        ToStringStyle.DEFAULT_STYLE.appendToString(buffer, "[a=value,]");
        assertEquals("a=value,,", buffer.toString());
    }

    @Test
    void testAppendToStringMissingContentEndAfterArrayClassName() {
        final ToStringStyle style = classNameStyle(true, true);
        final StringBuffer buffer = new StringBuffer("a=1,");
        // The only closing bracket belongs to the array class name.
        final String source = "int[]@abc[b=2";
        style.appendSuper(buffer, source);
        style.appendToString(buffer, source);
        assertEquals("a=1,", buffer.toString());
    }

    @Test
    void testAppendToStringMissingTrailingSeparator() {
        final StandardToStringStyle style = new StandardToStringStyle();
        style.setFieldSeparatorAtEnd(true);
        final StringBuffer buffer = new StringBuffer();
        style.appendToString(buffer, "[a=1]");
        assertEquals("a=1,", buffer.toString());
    }

    @Test
    void testAppendToStringOmittedContentStart() {
        final StandardToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendContentStart(final StringBuffer buffer) {
                // This style writes only the closing delimiter.
            }
        };
        style.setUseClassName(false);
        style.setUseIdentityHashCode(false);
        assertAppendToString(new Object(), style, "value");
    }

    @Test
    void testAppendToStringPartialFieldSeparator() {
        final StandardToStringStyle style = new StandardToStringStyle();
        style.setFieldSeparator("::");
        style.setFieldSeparatorAtEnd(true);
        final StringBuffer buffer = new StringBuffer("a=1::");
        style.appendToString(buffer, "[:]");
        assertEquals("a=1::" + ":" + "::", buffer.toString());
    }

    @ParameterizedTest
    @ValueSource(strings = { "1", "1, ", "1,\t", "1,\n  " })
    void testAppendToStringPlainBuffer(final String value) {
        final StandardToStringStyle style = new StandardToStringStyle();
        style.setFieldSeparatorAtStart(true);
        style.setFieldSeparatorAtEnd(true);
        style.setUseClassName(false);
        style.setUseIdentityHashCode(false);
        final ToStringBuilder builder = new ToStringBuilder(new Object(), style);
        builder.getStringBuffer().append("a=").append(value);
        final StringBuffer buffer = new StringBuffer(builder.getStringBuffer());
        style.appendToString(buffer, "[,b=2,]");
        style.appendToString(buffer, "[,c=3,]");
        final String result = builder.appendToString("[,b=2,]").appendToString("[,c=3,]").toString();
        assertEquals("[,a=" + value + ",b=2,c=3,]", result);
        assertEquals(result, buffer.append(']').toString());
        assertEquals(result, new ToStringBuilder(new Object(), style).appendSuper("[,a=" + value + "]").append("b", 2).append("c", 3).toString());
    }

    @Test
    void testAppendToStringSupplementaryClassName() {
        final StringBuffer buffer = new StringBuffer();
        // U+10400 is a Java identifier character represented by a surrogate pair.
        classNameStyle(false, false).appendToString(buffer, "example.Item\uD801\uDC00[I[nested]]");
        assertEquals("I[nested],", buffer.toString());
    }

    @Test
    void testAppendToStringWhitespaceFieldSeparator() {
        final StandardToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendFieldSeparator(final StringBuffer buffer) {
                if (!Character.isWhitespace(buffer.charAt(buffer.length() - 1))) {
                    buffer.append(' ');
                }
            }
        };
        style.setUseClassName(false);
        style.setUseIdentityHashCode(false);
        style.setContentStart("");
        style.setContentEnd("");
        style.setFieldSeparatorAtEnd(true);
        final Object base = new Object();
        final String first = new ToStringBuilder(base, style).append(',').toString();
        assertEquals(", ", first);
        assertEquals(first, new ToStringBuilder(base, style).appendToString(first).toString());
    }

    @ParameterizedTest(name = "wrap after column {0}, separator=''{1}''")
    @CsvSource({ "5, ','", "7, ','", "5, ', '", "7, ', '" })
    void testAppendToStringWrappingFieldSeparator(final int width, final String separator) {
        final StandardToStringStyle style = new StandardToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected void appendFieldSeparator(final StringBuffer buffer) {
                final int commaColumn = buffer.length() - buffer.lastIndexOf("\n");
                buffer.append(commaColumn > width ? ",\n" : getFieldSeparator());
            }
        };
        style.setFieldSeparator(separator);
        style.setFieldSeparatorAtEnd(true);
        style.setUseClassName(false);
        style.setUseIdentityHashCode(false);
        final Object base = new Object();
        final String first = new ToStringBuilder(base, style).append("a", 1).toString();
        final String second = new ToStringBuilder(base, style).append("b", 2).toString();
        final String both = new ToStringBuilder(base, style).append("a", 1).append("b", 2).toString();
        assertEquals("[a=1" + separator + "]", first);
        assertEquals("[a=1" + separator + "b=2,\n]", both);
        assertEquals(first, new ToStringBuilder(base, style).appendSuper(first).toString());
        assertEquals(both, new ToStringBuilder(base, style).appendToString(first).append("b", 2).toString());
        assertEquals(both, new ToStringBuilder(base, style).appendToString(both).toString());
        // Keep the separator already present in the copied text, even at a different column.
        assertEquals("[a=1" + separator + "b=2" + separator + "]", new ToStringBuilder(base, style).append("a", 1).appendToString(second).toString());
        final String wrapped = new ToStringBuilder(base, style, new StringBuffer("Type")).append("a", 1).toString();
        assertEquals("Type[a=1,\n]", wrapped);
        assertEquals("[a=1,\n]", new ToStringBuilder(base, style).appendSuper(wrapped).toString());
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
