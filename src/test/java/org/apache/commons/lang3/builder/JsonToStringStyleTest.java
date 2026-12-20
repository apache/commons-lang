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
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.nio.CharBuffer;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.BiConsumer;
import java.util.jar.Attributes;

import org.apache.commons.lang3.builder.ToStringStyleTest.Person;
import org.apache.commons.lang3.function.TriFunction;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests {@link JsonToStringStyleTest}.
 */
class JsonToStringStyleTest extends AbstractDefaultStyleTest {

    static class AcademyClass {
        Teacher teacher;
        List<Student> students;

        public List<Student> getStudents() {
            return students;
        }

        public Teacher getTeacher() {
            return teacher;
        }

        public void setStudents(final List<Student> students) {
            this.students = students;
        }

        public void setTeacher(final Teacher teacher) {
            this.teacher = teacher;
        }

        @Override
        public String toString() {
            return ToStringBuilder.reflectionToString(this);
        }
    }

    enum EmptyEnum {
    }

    enum Hobby {
        SPORT,
        BOOK,
        MUSIC
    }

    /**
     * An object with a Map field used to test {@code ToStringStyle.JsonToStringStyle}.
     */
    static class InnerMapObject {

        /**
         * Test String field.
         */
        String pid;

        /**
         * Test inner map field.
         */
        Map<String, Object> map;
    }

    /**
     * An object with nested object structures used to test {@code ToStringStyle.JsonToStringStyle}.
     */
    static class NestingPerson {

        /**
         * Test String field.
         */
        String pid;

        /**
         * Test nested object field.
         */
        Person person;
    }

    static class Student {
        List<Hobby> hobbies;

        public List<Hobby> getHobbies() {
            return hobbies;
        }

        public void setHobbies(final List<Hobby> hobbies) {
            this.hobbies = hobbies;
        }

        @Override
        public String toString() {
            return ToStringBuilder.reflectionToString(this);
        }
    }

    static class Teacher {
        Hobby[] hobbies;

        public Hobby[] getHobbies() {
            return hobbies;
        }

        public void setHobbies(final Hobby[] hobbies) {
            this.hobbies = hobbies;
        }

        @Override
        public String toString() {
            return ToStringBuilder.reflectionToString(this);
        }
    }

    private final Integer base = Integer.valueOf(5);

    /**
     * Checks the same JSON array as a reflected root and a named field, and verifies that unnamed appends are rejected.
     *
     * @param <T> the array type.
     * @param array the test array.
     * @param fieldName the JSON field name.
     * @param expected the expected JSON array.
     * @param append the typed append method without a field name.
     * @param appendNamed the typed append method with a field name.
     */
    private <T> void assertAppendArray(final T array, final String fieldName, final String expected, final BiConsumer<ToStringBuilder, T> append,
            final TriFunction<ToStringBuilder, String, T, ToStringBuilder> appendNamed) {
        assertEquals(expected, ToStringBuilder.reflectionToString(array));
        final ToStringBuilder builder = new ToStringBuilder(base);
        assertThrows(UnsupportedOperationException.class, () -> append.accept(builder, array));
        assertThrows(UnsupportedOperationException.class, () -> append.accept(builder, null));
        assertThrows(UnsupportedOperationException.class, () -> builder.append((Object) array));
        assertEquals("{\"" + fieldName + "\":" + expected + "}", appendNamed.apply(builder, fieldName, array).toString());
    }

    /**
     * Checks that the same text is escaped identically for each {@link CharSequence} implementation.
     *
     * @param text the unescaped field value.
     * @param expected the expected JSON object.
     */
    private void assertCharSequenceEscaped(final String text, final String expected) {
        for (final CharSequence value : new CharSequence[] { text, new StringBuilder(text), new StringBuffer(text), CharBuffer.wrap(text) }) {
            assertEquals(expected, new ToStringBuilder(base).append("name", value).toString(), value.getClass().getSimpleName());
        }
    }

    @Override
    ToStringStyle getStyle() {
        return ToStringStyle.JSON_STYLE;
    }

    @Test
    void testAppendSuper() {
        assertEquals(
                "{}",
                new ToStringBuilder(base).appendSuper(
                        "Integer@8888[" + System.lineSeparator() + "]")
                        .toString());
        assertEquals(
                "{}",
                new ToStringBuilder(base).appendSuper(
                        "Integer@8888[" + System.lineSeparator() + "  null"
                                + System.lineSeparator() + "]").toString());
        assertEquals(
                "{\"a\":\"hello\"}",
                new ToStringBuilder(base)
                        .appendSuper(
                                "Integer@8888[" + System.lineSeparator()
                                        + "]").append("a", "hello").toString());
        assertEquals(
                "{\"a\":\"hello\"}",
                new ToStringBuilder(base)
                        .appendSuper(
                                "Integer@8888[" + System.lineSeparator()
                                        + "  null" + System.lineSeparator()
                                        + "]").append("a", "hello").toString());
        assertEquals("{\"a\":\"hello\"}", new ToStringBuilder(base)
                .appendSuper(null).append("a", "hello").toString());

        assertEquals("{\"a\":\"hello\",\"b\":\"world\"}", new ToStringBuilder(base)
                .appendSuper("{\"a\":\"hello\"}").append("b", "world").toString());
    }

    @Test
    void testArray() {
        final Person p = new Person();
        p.name = "Jane Doe";
        p.age = 25;
        p.smoker = true;

        assertEquals(
                "{\"name\":\"Jane Doe\",\"age\":25,\"smoker\":true,\"groups\":['admin', 'manager', 'user']}",
                new ToStringBuilder(p).append("name", p.name)
                        .append("age", p.age).append("smoker", p.smoker)
                        .append("groups", new Object() {
                            @Override
                            public String toString() {
                                return "['admin', 'manager', 'user']";
                            }
                        })
                        .toString());
    }

    @Test
    void testArrayEnum() {
        final Teacher teacher = new Teacher();
        final Hobby[] hobbies = new Hobby[3];
        hobbies[0] = Hobby.BOOK;
        hobbies[1] = Hobby.SPORT;
        hobbies[2] = Hobby.MUSIC;

        teacher.setHobbies(hobbies);

        assertEqualsIfAccessible(teacher.toString(), "{\"hobbies\":[\"BOOK\",\"SPORT\",\"MUSIC\"]}");
        teacher.setHobbies(new Hobby[0]);
        assertEqualsIfAccessible(teacher.toString(), "{\"hobbies\":[]}");
        teacher.setHobbies(null);
        assertEquals(teacher.toString(), "{\"hobbies\":null}");
    }

    @Test
    void testBlank() {
        assertEquals("{}", new ToStringBuilder(base).toString());
    }

    @Test
    void testBooleanArray() {
        final boolean[] array = { true, false };
        assertAppendArray(array, "booleanArray", "[true,false]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testByteArray() {
        final byte[] array = { 1, 2, -3, 4 };
        assertAppendArray(array, "byteArray", "[1,2,-3,4]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testChar() {
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append('A').toString());
        assertEquals("{\"a\":\"A\"}", new ToStringBuilder(base).append("a", 'A').toString());
        assertEquals("{\"a\":\"A\",\"b\":\"B\"}", new ToStringBuilder(base).append("a", 'A').append("b", 'B').toString());
    }

    @Test
    void testCharArray() {
        final char[] array = { '1', '2', '3', '4' };
        assertAppendArray(array, "charArray", "[\"1\",\"2\",\"3\",\"4\"]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testCharSequenceIsEscaped() {
        assertCharSequenceEscaped("{},\"admin\":true,\"x\":{}", "{\"name\":\"{},\\\"admin\\\":true,\\\"x\\\":{}\"}");
        assertEquals("{\"name\":[\"[1]\"]}", new ToStringBuilder(base).append("name", Arrays.asList(new StringBuilder("[1]"))).toString());
    }

    @Test
    void testCharSequenceMapValueIsEscaped() {
        assertEquals("{\"name\":{\"key\":\"{},\\\"admin\\\":true,\\\"x\\\":{}\"}}",
                new ToStringBuilder(base).append("name", Collections.singletonMap("key", new StringBuilder("{},\"admin\":true,\"x\":{}"))).toString());
    }

    @Test
    void testCharSequenceObjectArrayElementIsEscaped() {
        assertEquals("{\"name\":[\"{},\\\"admin\\\":true,\\\"x\\\":{}\"]}",
                new ToStringBuilder(base).append("name", new Object[] { new StringBuilder("{},\"admin\":true,\"x\":{}") }).toString());
    }

    @Test
    void testCharSequencePlainTextIsEscaped() {
        assertCharSequenceEscaped("text\"\\\n\r\t\b\f", "{\"name\":\"text\\\"\\\\\\n\\r\\t\\b\\f\"}");
    }

    @Test
    void testCombineListAndEnum() {
        final Teacher teacher = new Teacher();

        final Hobby[] teacherHobbies = new Hobby[3];
        teacherHobbies[0] = Hobby.BOOK;
        teacherHobbies[1] = Hobby.SPORT;
        teacherHobbies[2] = Hobby.MUSIC;

        teacher.setHobbies(teacherHobbies);

        final Student john = new Student();
        john.setHobbies(Arrays.asList(Hobby.BOOK, Hobby.MUSIC));

        final Student alice = new Student();
        alice.setHobbies(new ArrayList<>());

        final Student bob = new Student();
        bob.setHobbies(Collections.singletonList(Hobby.BOOK));

        final ArrayList<Student> students = new ArrayList<>();
        students.add(john);
        students.add(alice);
        students.add(bob);

        final AcademyClass academyClass = new AcademyClass();
        academyClass.setStudents(students);
        academyClass.setTeacher(teacher);

        assertEqualsIfAccessible(academyClass.toString(),
                "{\"students\":[{\"hobbies\":[\"BOOK\",\"MUSIC\"]},{\"hobbies\":[]},{\"hobbies\":[\"BOOK\"]}],\"teacher\":{\"hobbies\":[\"BOOK\",\"SPORT\",\"MUSIC\"]}}");
    }

    @Test
    void testCyclicList() {
        final List<Object> list = new ArrayList<>();
        list.add(list);
        assertEquals("{\"list\":[\"" + expectedIdentity(list) + "\"]}", new ToStringBuilder(base).append("list", list).toString());
    }

    @Test
    void testCyclicMap() {
        final Map<String, Object> map = new HashMap<>();
        map.put("self", map);
        assertEquals("{\"map\":{\"self\":\"" + expectedIdentity(map) + "\"}}", new ToStringBuilder(base).append("map", map).toString());
    }

    @Test
    void testCyclicObjectArray() {
        final Object[] array = new Object[1];
        array[0] = array;
        final String value = "[\"" + expectedIdentity(array) + "\"]";
        assertEquals(value, ReflectionToStringBuilder.toString(array, getStyle()));
        final String expected = "{\"array\":" + value + "}";
        assertEquals(expected, new ToStringBuilder(base).append("array", (Object) array).toString());
        assertEquals(expected, new ToStringBuilder(base).append("array", array).toString());
        assertEquals(expected, new ToStringBuilder(base).append("array", array, true).toString());
    }

    @Test
    void testCyclicObjectArrayThroughNestedBuilder() {
        final Object[] array = new Object[1];
        array[0] = new Object() {
            @Override
            public String toString() {
                return new ToStringBuilder(this).append("back", array).toString();
            }
        };
        final String value = "[{\"back\":\"" + expectedIdentity(array) + "\"}]";
        assertEquals(value, ReflectionToStringBuilder.toString(array, getStyle()));
        final String expected = "{\"array\":" + value + "}";
        assertEquals(expected, new ToStringBuilder(base).append("array", array).toString());
        assertEquals(expected, new ToStringBuilder(base).append("array", (Object) array).toString());
    }

    @Test
    void testDate() {
        final Date now = new Date();
        final Date afterNow = new Date(System.currentTimeMillis() + 1);

        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append(now).toString());

        assertEquals("{\"now\":\"" + now + "\"}", new ToStringBuilder(base).append("now", now).toString());
        assertEquals("{\"now\":\"" + now + "\",\"after\":\"" + afterNow + "\"}",
                new ToStringBuilder(base).append("now", now).append("after", afterNow).toString());
    }

    @Test
    void testDoubleArray() {
        final double[] array = { 1, 2, -3, 4, -0.0, Double.NaN, Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY };
        assertAppendArray(array, "doubleArray", "[1.0,2.0,-3.0,4.0,-0.0,\"NaN\",\"Infinity\",\"-Infinity\"]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testEmptyCollectionIgnoresToString() {
        final List<String> items = new ArrayList<String>() {
            private static final long serialVersionUID = 1L;

            @Override
            public String toString() {
                throw new AssertionError("Unexpected call to the collection's toString()");
            }
        };
        assertEquals("{\"items\":[]}", new ToStringBuilder(base).append("items", items).toString());
    }

    @Test
    void testEmptyMapIgnoresToString() {
        assertEquals("{\"attributes\":{}}", new ToStringBuilder(base).append("attributes", new Attributes()).toString());
    }

    @Test
    void testFloatArray() {
        final float[] array = { 1, 2, -3, 4, 0.1f, Float.NaN, Float.POSITIVE_INFINITY, Float.NEGATIVE_INFINITY };
        assertAppendArray(array, "floatArray", "[1.0,2.0,-3.0,4.0,0.1,\"NaN\",\"Infinity\",\"-Infinity\"]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testFloatingPointValuesInContainers() {
        final List<Number> values = Arrays.asList(0.1f, Double.NaN, Float.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY, new BigDecimal("1E+400"));
        assertEquals("{\"map\":{\"values\":[0.1,\"NaN\",\"Infinity\",\"-Infinity\",1E+400]}}",
                new ToStringBuilder(base).append("map", Collections.singletonMap("values", values)).toString());
    }

    @Test
    void testIntArray() {
        final int[] array = { 1, 2, -3, 4 };
        assertAppendArray(array, "intArray", "[1,2,-3,4]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testLANG1395() {
        assertEquals("{\"name\":\"value\"}", new ToStringBuilder(base).append("name", "value").toString());
        assertEquals("{\"name\":\"\"}", new ToStringBuilder(base).append("name", "").toString());
        assertEquals("{\"name\":\"\\\"\"}", new ToStringBuilder(base).append("name", '"').toString());
        assertEquals("{\"name\":\"\\\\\"}", new ToStringBuilder(base).append("name", '\\').toString());
        assertEquals("{\"name\":\"Let's \\\"quote\\\" this\"}", new ToStringBuilder(base).append("name", "Let's \"quote\" this").toString());
    }

    @Test
    void testLANG1396() {
        assertEquals("{\"Let's \\\"quote\\\" this\":\"value\"}", new ToStringBuilder(base).append("Let's \"quote\" this", "value").toString());
    }

    @Test
    void testList() {
        final Student student = new Student();
        final ArrayList<Hobby> objects = new ArrayList<>();

        objects.add(Hobby.BOOK);
        objects.add(Hobby.SPORT);
        objects.add(Hobby.MUSIC);

        student.setHobbies(objects);

        assertEqualsIfAccessible(student.toString(), "{\"hobbies\":[\"BOOK\",\"SPORT\",\"MUSIC\"]}");
        student.setHobbies(new ArrayList<>());
        assertEqualsIfAccessible(student.toString(), "{\"hobbies\":[]}");
        student.setHobbies(null);
        assertEquals(student.toString(), "{\"hobbies\":null}");
    }

    @Test
    void testLong() {
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append(3L).toString());

        assertEquals("{\"a\":3}", new ToStringBuilder(base).append("a", 3L)
                .toString());
        assertEquals("{\"a\":3,\"b\":4}",
                new ToStringBuilder(base).append("a", 3L).append("b", 4L)
                        .toString());
    }

    @Test
    void testLongArray() {
        final long[] array = { 1, 2, -3, 4 };
        assertAppendArray(array, "longArray", "[1,2,-3,4]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testLongArrayArray() {
        final long[][] array = { { 1, 2 }, null, { 5 } };
        assertAppendArray(array, "matrix", "[[1,2],null,[5]]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testMapSkipNullKey() {
        final Map<String, Object> map = new LinkedHashMap<>();
        map.put("k1", "v1");
        map.put(null, "v2");

        assertEquals("{\"map\":{\"k1\":\"v1\"}}",
                new ToStringBuilder(base).append("map", map).toString());
    }

    @Test
    void testNestedMaps() {
        final Map<String, Object> innerMap = new LinkedHashMap<>();
        innerMap.put("k2.1", "v2.1");
        innerMap.put("k2.2", "v2.2");
        final Map<String, Object> baseMap = new LinkedHashMap<>();
        baseMap.put("k1", "v1");
        baseMap.put("k2", innerMap);

        final InnerMapObject object = new InnerMapObject() {
            @Override
            public String toString() {
                return new ToStringBuilder(this).append("pid", this.pid).append("map", this.map).toString();
            }
        };
        object.pid = "dummy-text";
        object.map = baseMap;

        assertEquals("{\"object\":{\"pid\":\"dummy-text\",\"map\":{\"k1\":\"v1\",\"k2\":{\"k2.1\":\"v2.1\",\"k2.2\":\"v2.2\"}}}}",
                new ToStringBuilder(base).append("object", object).toString());
    }

    @Test
    void testNestingPerson() {
        final Person p = new Person() {
            @Override
            public String toString() {
                return new ToStringBuilder(this).append("name", this.name).append("age", this.age).append("smoker", this.smoker).toString();
            }
        };
        p.name = "Jane Doe";
        p.age = 25;
        p.smoker = true;

        final NestingPerson nestP = new NestingPerson();
        nestP.pid = "#1@Jane";
        nestP.person = p;

        assertEquals("{\"pid\":\"#1@Jane\",\"person\":{\"name\":\"Jane Doe\",\"age\":25,\"smoker\":true}}",
                new ToStringBuilder(nestP).append("pid", nestP.pid).append("person", nestP.person).toString());
    }

    @ParameterizedTest
    @ValueSource(doubles = { Double.NaN, Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY })
    void testNonFiniteFloatingPoint(final double value) {
        final String expected = "{\"value\":\"" + value + "\"}";
        assertEquals(expected, new ToStringBuilder(base).append("value", value).toString());
        assertEquals(expected, new ToStringBuilder(base).append("value", (float) value).toString());
        assertEquals(expected, new ToStringBuilder(base).append("value", Double.valueOf(value)).toString());
        assertEquals(expected, new ToStringBuilder(base).append("value", Float.valueOf((float) value)).toString());
    }

    @Test
    void testNull() {
        assertEquals("null", new ToStringBuilder(null).toString());
    }

    @Test
    void testObject() {
        final Integer i3 = Integer.valueOf(3);
        final Integer i4 = Integer.valueOf(4);
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append((Object) null).toString());
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append(i3).toString());
        assertEquals("{\"a\":null}", new ToStringBuilder(base).append("a", (Object) null).toString());
        assertEquals("{\"a\":3}", new ToStringBuilder(base).append("a", i3).toString());
        assertEquals("{\"a\":3,\"b\":4}", new ToStringBuilder(base).append("a", i3).append("b", i4).toString());
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append("a", i3, false).toString());
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append("a", new ArrayList<>(), false).toString());
        assertEquals("{\"a\":[]}", new ToStringBuilder(base).append("a", new ArrayList<>(), true).toString());
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append("a", new HashMap<>(), false).toString());
        assertEquals("{\"a\":{}}", new ToStringBuilder(base).append("a", new HashMap<>(), true).toString());
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append("a", (Object) new String[0], false).toString());
        assertEquals("{\"a\":[]}", new ToStringBuilder(base).append("a", (Object) new String[0], true).toString());
        assertThrows(UnsupportedOperationException.class, () -> new ToStringBuilder(base).append("a", (Object) new int[] { 1, 2, 3 }, false).toString());
        assertEquals("{\"a\":[1,2,3]}", new ToStringBuilder(base).append("a", (Object) new int[] { 1, 2, 3 }, true).toString());
        assertThrows(UnsupportedOperationException.class,
                () -> new ToStringBuilder(base).append("a", (Object) new String[] { "v", "x", "y", "z" }, false).toString());
        assertEquals("{\"a\":[\"v\",\"x\",\"y\",\"z\"]}", new ToStringBuilder(base).append("a", (Object) new String[] { "v", "x", "y", "z" }, true).toString());
    }

    @Test
    void testObjectArray() {
        final Object[] array = { null, base, new int[] { 3, 6 } };
        assertAppendArray(array, "objectArray", "[null,5,[3,6]]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @ParameterizedTest
    @ValueSource(strings = { "{\"id\":1}", "[1,2]" })
    void testObjectReturningJsonCallsToStringOnce(final String json) {
        final class JsonValue {
            private int calls;

            @Override
            public String toString() {
                return ++calls == 1 ? json : "changed";
            }
        }
        final JsonValue value = new JsonValue();
        assertEquals("{\"value\":" + json + "}", new ToStringBuilder(base).append("value", value).toString());
        assertEquals(1, value.calls);
    }

    @Test
    void testObjectWithInnerMap() {
        final Map<String, Object> map = new LinkedHashMap<>();
        map.put("k1", "value1");
        map.put("k2", 2);

        final InnerMapObject object = new InnerMapObject() {
            @Override
            public String toString() {
                return new ToStringBuilder(this).append("pid", this.pid).append("map", this.map).toString();
            }
        };
        object.pid = "dummy-text";
        object.map = map;

        assertEquals("{\"object\":{\"pid\":\"dummy-text\",\"map\":{\"k1\":\"value1\",\"k2\":2}}}",
                new ToStringBuilder(base).append("object", object).toString());
    }

    @Test
    void testPerson() {
        final Person p = new Person();
        p.name = "Jane Doe";
        p.age = 25;
        p.smoker = true;

        assertEquals(
                "{\"name\":\"Jane Doe\",\"age\":25,\"smoker\":true}",
                new ToStringBuilder(p).append("name", p.name)
                        .append("age", p.age).append("smoker", p.smoker)
                        .toString());
    }

    @Test
    void testReflectedArray() {
        assertEquals("[]", ReflectionToStringBuilder.toString(new Object[0], getStyle()));
        final Object[] array = { new int[0], "\"\n", null };
        final String value = "[[],\"\\\"\\n\",null]";
        final StringBuffer buffer = new StringBuffer("prefix");
        assertEquals("prefix" + value, new ReflectionToStringBuilder(array, getStyle(), buffer).build());
        assertEquals("prefix" + value, buffer.toString());
        assertEquals(value, new ReflectionToStringBuilder(array, getStyle()).reflectionAppendArray(array).build());
        assertEquals("{\"values\":" + value + "}", new ToStringBuilder(array, getStyle()).append("values", array).build());
    }

    @Test
    void testReflectedArrayFailurePreservesEnclosingRegistration() {
        final int[] array = { 1, 2 };
        final ToStringBuilder enclosing = new ToStringBuilder(array, ToStringStyle.DEFAULT_STYLE);
        try {
            final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(array, getStyle()) {
                @Override
                public StringBuffer getStringBuffer() {
                    final StringBuffer buffer = super.getStringBuffer();
                    if (buffer.length() > 0 && buffer.charAt(buffer.length() - 1) == ']') {
                        throw new IllegalStateException("Cannot read completed array");
                    }
                    return buffer;
                }
            };
            assertThrows(IllegalStateException.class, builder::build);
            assertTrue(ToStringStyle.isRegistered(array));
        } finally {
            enclosing.build();
        }
    }

    @Test
    void testReflectedArrayOverrideAppendsNamedField() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new int[] { 1, 2 }, getStyle()) {
            @Override
            public ReflectionToStringBuilder reflectionAppendArray(final Object array) {
                append("values", array);
                return this;
            }
        };
        assertEquals("{\"values\":[1,2]}", builder.build());
    }

    @Test
    void testReflectedArrayOverrideKeepsLiteralBrace() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new int[] { 1, 2 }, getStyle()) {
            @Override
            public ReflectionToStringBuilder reflectionAppendArray(final Object array) {
                getStringBuffer().append("\"text\":\"{");
                super.reflectionAppendArray(array);
                getStringBuffer().append("}\"");
                return this;
            }
        };
        assertEquals("{\"text\":\"{[1,2]}\"}", builder.build());
    }

    @Test
    void testReflectedArrayOverrideRecoversFromFailure() {
        final Object broken = new Object() {
            @Override
            public String toString() {
                throw new IllegalStateException();
            }
        };
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Object[] { broken }, getStyle()) {
            @Override
            public ReflectionToStringBuilder reflectionAppendArray(final Object array) {
                final int length = getStringBuffer().length();
                assertThrows(IllegalStateException.class, () -> super.reflectionAppendArray(array));
                getStringBuffer().setLength(length);
                append("fallback", true);
                return this;
            }
        };
        assertEquals("{\"fallback\":true}", builder.build());
    }

    @Test
    void testReflectedArrayPreservesEnclosingRegistration() {
        final int[] array = { 1, 2 };
        final ToStringBuilder enclosing = new ToStringBuilder(array, ToStringStyle.DEFAULT_STYLE);
        try {
            assertEquals("[1,2]", ReflectionToStringBuilder.toString(array, getStyle()));
            assertTrue(ToStringStyle.isRegistered(array));
        } finally {
            enclosing.build();
        }
    }

    @Test
    void testRejectsSummaryBeforeAppending() {
        final StringBuffer buffer = new StringBuffer("{");
        final ToStringStyle style = ToStringStyle.JSON_STYLE;
        assertThrows(UnsupportedOperationException.class, () -> style.append(buffer, "field", new int[] { 1 }, false));
        assertThrows(UnsupportedOperationException.class, () -> style.append(buffer, "field", (Object[]) null, false));
        assertThrows(UnsupportedOperationException.class, () -> style.append(buffer, "field", (Object) null, false));
        assertEquals("{", buffer.toString());
    }

    @Test
    void testRootMap() {
        final Map<String, Object> map = new LinkedHashMap<>();
        map.put("k1", "v1");
        map.put("k2", 2);

        assertEquals("{\"map\":{\"k1\":\"v1\",\"k2\":2}}",
                new ToStringBuilder(base).append("map", map).toString());
    }

    @Test
    void testShortArray() {
        final short[] array = { 1, 2, -3, 4 };
        assertAppendArray(array, "shortArray", "[1,2,-3,4]", ToStringBuilder::append, ToStringBuilder::append);
    }

    @Test
    void testUnicodeFieldName() {
        assertEquals("{\"\\u6D4B\\u8BD5\":\"value\"}", new ToStringBuilder(base).append("\u6D4B\u8BD5", "value").toString());
    }

    @Test
    void testUnicodeString() {
        assertEquals("{\"name\":\"\\u6D4B\\u8BD5\"}", new ToStringBuilder(base).append("name", "\u6D4B\u8BD5").toString());
    }

    @Test
    void testUnicodeStringWithEscapedCharacters() {
        final String value = "\u6D4B\u8BD5 \"\\\n\r\t\b\f";
        final String expected = "{\"name\":\"\\u6D4B\\u8BD5 \\\"\\\\\\n\\r\\t\\b\\f\"}";
        assertEquals(expected, new ToStringBuilder(base).append("name", value).toString());
    }

    @Test
    void testUnicodeSupplementaryCharacter() {
        assertEquals("{\"name\":\"\\uD83D\\uDE00\"}", new ToStringBuilder(base).append("name", "\uD83D\uDE00").toString());
    }
}
