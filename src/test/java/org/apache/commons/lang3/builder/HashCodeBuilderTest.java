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

import static org.apache.commons.lang3.LangAssertions.assertIllegalArgumentException;
import static org.apache.commons.lang3.LangAssertions.assertNullPointerException;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Collections;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.ClearSystemProperty;
import org.junitpioneer.jupiter.SetSystemProperty;

/**
 * Tests {@link HashCodeBuilder}.
 */
class HashCodeBuilderTest extends AbstractLangTest {

    /**
     * Holds a {@link ReflectionHashCodeMember} and is itself reflection hashed.
     */
    static final class ReflectionHashCodeHolder {
        final ReflectionHashCodeMember member;

        ReflectionHashCodeHolder(final ReflectionHashCodeMember member) {
            this.member = member;
        }

        @Override
        public boolean equals(final Object o) {
            return EqualsBuilder.reflectionEquals(this, o);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }
    }
    /**
     * A reflection test fixture whose {@code hashCode()} is reflection based.
     */
    static final class ReflectionHashCodeMember {
        final int value;

        ReflectionHashCodeMember(final int value) {
            this.value = value;
        }

        @Override
        public boolean equals(final Object o) {
            return EqualsBuilder.reflectionEquals(this, o);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }
    }

    /**
     * A reflection test fixture.
     */
    static class ReflectionTestCycleA {
        ReflectionTestCycleB b;

        @Override
        public boolean equals(final Object o) {
            // Pairs with hashCode()
            return super.equals(o);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }
    }

    /**
     * A reflection test fixture.
     */
    static class ReflectionTestCycleB {
        ReflectionTestCycleA a;

        @Override
        public boolean equals(final Object o) {
            // Pairs with hashCode()
            return super.equals(o);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }
    }

    static class TestObject {
        private int a;

        TestObject(final int a) {
            this.a = a;
        }

        @Override
        public boolean equals(final Object o) {
            if (o == this) {
                return true;
            }
            if (!(o instanceof TestObject)) {
                return false;
            }
            final TestObject rhs = (TestObject) o;
            return a == rhs.a;
        }

        public int getA() {
            return a;
        }

        @Override
        public int hashCode() {
            return a;
        }

        public void setA(final int a) {
            this.a = a;
        }
    }

    static class TestObjectHashCodeExclude {
        @HashCodeExclude
        private final int a;
        private final int b;

        TestObjectHashCodeExclude(final int a, final int b) {
            this.a = a;
            this.b = b;
        }

        public int getA() {
            return a;
        }

        public int getB() {
            return b;
        }
    }

    static class TestObjectHashCodeExclude2 {
        @HashCodeExclude
        private final int a;
        @HashCodeExclude
        private final int b;

        TestObjectHashCodeExclude2(final int a, final int b) {
            this.a = a;
            this.b = b;
        }

        public int getA() {
            return a;
        }

        public int getB() {
            return b;
        }
    }

    static class TestObjectWithMultipleFields {
        @SuppressWarnings("unused")
        private final int one;

        @SuppressWarnings("unused")
        private final int two;

        @SuppressWarnings("unused")
        private final int three;

        TestObjectWithMultipleFields(final int one, final int two, final int three) {
            this.one = one;
            this.two = two;
            this.three = three;
        }
    }

    static class TestSubObject extends TestObject {
        private int b;

        @SuppressWarnings("unused")
        private transient int t;

        TestSubObject() {
            super(0);
        }

        TestSubObject(final int a, final int b, final int t) {
            super(a);
            this.b = b;
            this.t = t;
        }

        @Override
        public boolean equals(final Object o) {
            if (o == this) {
                return true;
            }
            if (!(o instanceof TestSubObject)) {
                return false;
            }
            final TestSubObject rhs = (TestSubObject) o;
            return super.equals(o) && b == rhs.b;
        }

        @Override
        public int hashCode() {
            return b * INITIAL + super.hashCode();
        }

    }

    private static final int INITIAL = 17;

    private static final int CONSTANT = 37;

    /**
     * Checks the initial value and the running hash after successive appends.
     *
     * @param initial the expected initial value.
     * @param multiplier the expected multiplier.
     * @param builder the instance to exercise.
     */
    private static void assertHashCode(final int initial, final int multiplier, final HashCodeBuilder builder) {
        assertEquals(initial, builder.toHashCode());
        final int first = initial * multiplier + 42;
        assertEquals(first, builder.append(42).toHashCode());
        assertEquals(first * multiplier - 7, builder.append(-7).build().intValue());
    }

    @Test
    void testAppendObjectReentrantHashCode() {
        final HashCodeBuilder builder = new HashCodeBuilder();
        final Object object = new Object() {
            @Override
            public boolean equals(final Object obj) {
                return this == obj;
            }

            @Override
            public int hashCode() {
                builder.append(42);
                return 7;
            }
        };
        assertEquals(INITIAL * CONSTANT + 7, builder.append(object).toHashCode());
    }

    /**
     * {@code append(Object)} must not collapse an object whose own {@code hashCode()} is reflection based to the bare
     * initial value. Regression for the cycle guard leaking into the reflection registry.
     */
    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testAppendObjectReflectionHashCodeNotPoisoned() {
        final ReflectionHashCodeMember member = new ReflectionHashCodeMember(42);
        assertEquals(INITIAL * CONSTANT + member.hashCode(),
            new HashCodeBuilder(INITIAL, CONSTANT).append((Object) member).toHashCode());

        // The same defect reached through a normal, acyclic graph: a nested object's content must still influence
        // the enclosing reflection hash.
        final int h1 = new ReflectionHashCodeHolder(new ReflectionHashCodeMember(1)).hashCode();
        final int h2 = new ReflectionHashCodeHolder(new ReflectionHashCodeMember(2)).hashCode();
        assertNotEquals(h1, h2);

        assertTrue(HashCodeBuilder.getReflectionGuard().countReferences() == 0);
    }

    @Test
    void testArrayUsesOverriddenAppend() {
        final HashCodeBuilder builder = new HashCodeBuilder(3, 5) {
            @Override
            public HashCodeBuilder append(final int value) {
                return super.append(value + 1);
            }
        };
        assertEquals(3, builder.append(new int[0]).toHashCode());
        assertEquals(15, builder.append((int[]) null).toHashCode());
        assertEquals((15 * 5 + 2) * 5 + 3, builder.append(new int[] { 1, 2 }).toHashCode());
        final int hash = builder.toHashCode();
        assertEquals((hash * 5 + 4) * 5 + 6, builder.append((byte) 4).appendSuper(6).toHashCode());
    }

    @Test
    void testBoolean() {
        assertEquals(INITIAL * CONSTANT + 0, new HashCodeBuilder(INITIAL, CONSTANT).append(true).toHashCode());
        assertEquals(INITIAL * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append(false).toHashCode());
    }

    @Test
    void testBooleanArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((boolean[]) null).toHashCode());
        final boolean[] obj = new boolean[2];
        assertEquals((INITIAL * CONSTANT + 1) * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = true;
        assertEquals((INITIAL * CONSTANT + 0) * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = false;
        assertEquals((INITIAL * CONSTANT + 0) * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testBooleanArrayAsObject() {
        final boolean[] obj = new boolean[2];
        assertEquals((INITIAL * CONSTANT + 1) * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = true;
        assertEquals((INITIAL * CONSTANT + 0) * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = false;
        assertEquals((INITIAL * CONSTANT + 0) * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testBooleanMultiArray() {
        final boolean[][] obj = new boolean[2][];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = new boolean[0];
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = new boolean[1];
        assertEquals((INITIAL * CONSTANT + 1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = new boolean[2];
        assertEquals(((INITIAL * CONSTANT + 1) * CONSTANT + 1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0][0] = true;
        assertEquals(((INITIAL * CONSTANT + 0) * CONSTANT + 1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = new boolean[1];
        assertEquals(((INITIAL * CONSTANT + 0) * CONSTANT + 1) * CONSTANT + 1, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testBuilderDefaults() {
        assertHashCode(INITIAL, CONSTANT, HashCodeBuilder.builder().get());
        assertHashCode(INITIAL, CONSTANT, new HashCodeBuilder());
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testBuilderDefaultsWithForceAccessible(final boolean forceAccessible) {
        final HashCodeBuilder builder = HashCodeBuilder.builder().setForceAccessible(forceAccessible).get();
        assertEquals(forceAccessible, builder.isForceAccessible());
        assertHashCode(INITIAL, CONSTANT, builder);
    }

    @ParameterizedTest
    @ValueSource(ints = { Integer.MIN_VALUE + 1, -3, -1, 1, 13, Integer.MAX_VALUE })
    void testBuilderInitialValueOnly(final int initial) {
        assertHashCode(initial, CONSTANT, HashCodeBuilder.builder().setInitialOddNumber(initial).get());
    }

    @ParameterizedTest
    @ValueSource(ints = { Integer.MIN_VALUE + 1, -3, -1, 1, 19, Integer.MAX_VALUE })
    void testBuilderMultiplierOnly(final int multiplier) {
        assertHashCode(INITIAL, multiplier, HashCodeBuilder.builder().setMultiplierOddNumber(multiplier).get());
    }

    @ParameterizedTest
    @ValueSource(ints = { Integer.MIN_VALUE, -2, 0, 2, Integer.MAX_VALUE - 1 })
    void testBuilderRejectsEvenNumbers(final int even) {
        final HashCodeBuilder.Builder initial = HashCodeBuilder.builder().setInitialOddNumber(even);
        assertIllegalArgumentException(initial::get);
        assertHashCode(13, CONSTANT, initial.setInitialOddNumber(13).get());

        final HashCodeBuilder.Builder multiplier = HashCodeBuilder.builder().setMultiplierOddNumber(even);
        assertIllegalArgumentException(multiplier::get);
        assertHashCode(INITIAL, 19, multiplier.setMultiplierOddNumber(19).get());
    }

    @Test
    void testBuilderReuse() {
        final HashCodeBuilder.Builder builder = HashCodeBuilder.builder();
        final HashCodeBuilder first = builder.get();
        final HashCodeBuilder second = builder.get();
        assertNotSame(first, second);
        final HashCodeBuilder custom = builder.setMultiplierOddNumber(-19).setInitialOddNumber(-13).get();
        assertHashCode(INITIAL, CONSTANT, first);
        assertHashCode(INITIAL, CONSTANT, second);
        assertHashCode(-13, -19, custom);
        assertHashCode(-13, -19, builder.get());
    }

    @Test
    void testByte() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((byte) 0).toHashCode());
        assertEquals(INITIAL * CONSTANT + 123, new HashCodeBuilder(INITIAL, CONSTANT).append((byte) 123).toHashCode());
    }

    @Test
    void testByteArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((byte[]) null).toHashCode());
        final byte[] obj = new byte[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = (byte) 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = (byte) 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testByteArrayAsObject() {
        final byte[] obj = new byte[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = (byte) 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = (byte) 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testChar() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((char) 0).toHashCode());
        assertEquals(INITIAL * CONSTANT + 1234, new HashCodeBuilder(INITIAL, CONSTANT).append((char) 1234).toHashCode());
    }

    @Test
    void testCharArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((char[]) null).toHashCode());
        final char[] obj = new char[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = (char) 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = (char) 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testCharArrayAsObject() {
        final char[] obj = new char[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = (char) 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = (char) 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testConstructorExEvenFirst() {
        assertIllegalArgumentException(() -> new HashCodeBuilder(2, 3));
    }

    @Test
    void testConstructorExEvenNegative() {
        assertIllegalArgumentException(() -> new HashCodeBuilder(-2, -2));
    }

    @Test
    void testConstructorExEvenSecond() {
        assertIllegalArgumentException(() -> new HashCodeBuilder(3, 2));
    }

    @Test
    void testConstructorExZero() {
        assertIllegalArgumentException(() -> new HashCodeBuilder(0, 0));
    }

    @Test
    void testDouble() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(0d).toHashCode());
        final double d = 1234567.89;
        final long l = Double.doubleToLongBits(d);
        assertEquals(INITIAL * CONSTANT + (int) (l ^ l >> 32), new HashCodeBuilder(INITIAL, CONSTANT).append(d).toHashCode());
    }

    @Test
    void testDoubleArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((double[]) null).toHashCode());
        final double[] obj = new double[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = 5.4d;
        final long l1 = Double.doubleToLongBits(5.4d);
        final int h1 = (int) (l1 ^ l1 >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = 6.3d;
        final long l2 = Double.doubleToLongBits(6.3d);
        final int h2 = (int) (l2 ^ l2 >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT + h2, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testDoubleArrayAsObject() {
        final double[] obj = new double[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = 5.4d;
        final long l1 = Double.doubleToLongBits(5.4d);
        final int h1 = (int) (l1 ^ l1 >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = 6.3d;
        final long l2 = Double.doubleToLongBits(6.3d);
        final int h2 = (int) (l2 ^ l2 >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT + h2, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testEquals() {
        final HashCodeBuilder hcb1 = new HashCodeBuilder(INITIAL, CONSTANT).append(1).append('a');
        final HashCodeBuilder hcb2 = new HashCodeBuilder(INITIAL, CONSTANT).append(1).append('a');
        final HashCodeBuilder hcb3 = new HashCodeBuilder(INITIAL, CONSTANT).append(2).append('c');
        assertEquals(hcb1, hcb1);
        assertEquals(hcb1, hcb2);
        assertEquals(hcb2, hcb1);
        assertNotEquals(hcb1, hcb3);
        assertNotEquals(hcb2, hcb3);
    }

    @Test
    void testFloat() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(0f).toHashCode());
        final float f = 1234.89f;
        final int i = Float.floatToIntBits(f);
        assertEquals(INITIAL * CONSTANT + i, new HashCodeBuilder(INITIAL, CONSTANT).append(f).toHashCode());
    }

    @Test
    void testFloatArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((float[]) null).toHashCode());
        final float[] obj = new float[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = 5.4f;
        final int h1 = Float.floatToIntBits(5.4f);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = 6.3f;
        final int h2 = Float.floatToIntBits(6.3f);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT + h2, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testFloatArrayAsObject() {
        final float[] obj = new float[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = 5.4f;
        final int h1 = Float.floatToIntBits(5.4f);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = 6.3f;
        final int h2 = Float.floatToIntBits(6.3f);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT + h2, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testInt() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(0).toHashCode());
        assertEquals(INITIAL * CONSTANT + 123456, new HashCodeBuilder(INITIAL, CONSTANT).append(123456).toHashCode());
    }

    @Test
    void testIntArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((int[]) null).toHashCode());
        final int[] obj = new int[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testIntArrayAsObject() {
        final int[] obj = new int[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testLong() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(0L).toHashCode());
        assertEquals(INITIAL * CONSTANT + (int) (123456789L ^ 123456789L >> 32), new HashCodeBuilder(INITIAL, CONSTANT).append(
                123456789L).toHashCode());
    }

    @Test
    void testLongArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((long[]) null).toHashCode());
        final long[] obj = new long[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = 5L;
        final int h1 = (int) (5L ^ 5L >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = 6L;
        final int h2 = (int) (6L ^ 6L >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT + h2, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testLongArrayAsObject() {
        final long[] obj = new long[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = 5L;
        final int h1 = (int) (5L ^ 5L >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = 6L;
        final int h2 = (int) (6L ^ 6L >> 32);
        assertEquals((INITIAL * CONSTANT + h1) * CONSTANT + h2, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testObject() {
        Object obj = null;
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj = new Object();
        assertEquals(INITIAL * CONSTANT + obj.hashCode(), new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testObjectArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object[]) null).toHashCode());
        final Object[] obj = new Object[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = new Object();
        assertEquals((INITIAL * CONSTANT + obj[0].hashCode()) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = new Object();
        assertEquals((INITIAL * CONSTANT + obj[0].hashCode()) * CONSTANT + obj[1].hashCode(), new HashCodeBuilder(INITIAL, CONSTANT).append(obj)
                .toHashCode());
    }

    @Test
    void testObjectArrayAsObject() {
        final Object[] obj = new Object[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = new Object();
        assertEquals((INITIAL * CONSTANT + obj[0].hashCode()) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = new Object();
        assertEquals((INITIAL * CONSTANT + obj[0].hashCode()) * CONSTANT + obj[1].hashCode(), new HashCodeBuilder(INITIAL, CONSTANT).append(
                (Object) obj).toHashCode());
    }

    @Test
    void testObjectBuild() {
        Object obj = null;
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).build().intValue());
        obj = new Object();
        assertEquals(INITIAL * CONSTANT + obj.hashCode(), new HashCodeBuilder(INITIAL, CONSTANT).append(obj).build().intValue());
    }

    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testReflectionHashCode() {
        assertEquals(INITIAL * CONSTANT, HashCodeBuilder.reflectionHashCode(new TestObject(0)));
        assertEquals(INITIAL * CONSTANT + 123456, HashCodeBuilder.reflectionHashCode(new TestObject(123456)));
    }

    @Test
    void testReflectionHashCodeEx1() {
        assertIllegalArgumentException(() -> HashCodeBuilder.reflectionHashCode(0, 0, new TestObject(0), true));
    }

    @Test
    void testReflectionHashCodeEx2() {
        assertIllegalArgumentException(() -> HashCodeBuilder.reflectionHashCode(2, 2, new TestObject(0), true));
    }

    @Test
    void testReflectionHashCodeEx3() {
        assertNullPointerException(() -> HashCodeBuilder.reflectionHashCode(13, 19, null, true));
    }

    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testReflectionHashCodeExcludeFields() {
        final TestObjectWithMultipleFields x = new TestObjectWithMultipleFields(1, 2, 3);

        assertEquals(((INITIAL * CONSTANT + 1) * CONSTANT + 3) * CONSTANT + 2, HashCodeBuilder.reflectionHashCode(x));

        assertEquals(((INITIAL * CONSTANT + 1) * CONSTANT + 3) * CONSTANT + 2, HashCodeBuilder.reflectionHashCode(x, (String[]) null));
        assertEquals(((INITIAL * CONSTANT + 1) * CONSTANT + 3) * CONSTANT + 2, HashCodeBuilder.reflectionHashCode(x));
        assertEquals(((INITIAL * CONSTANT + 1) * CONSTANT + 3) * CONSTANT + 2, HashCodeBuilder.reflectionHashCode(x, "xxx"));

        assertEquals((INITIAL * CONSTANT + 1) * CONSTANT + 3, HashCodeBuilder.reflectionHashCode(x, "two"));
        assertEquals((INITIAL * CONSTANT + 1) * CONSTANT + 2, HashCodeBuilder.reflectionHashCode(x, "three"));

        assertEquals(INITIAL * CONSTANT + 1, HashCodeBuilder.reflectionHashCode(x, "two", "three"));

        assertEquals(INITIAL, HashCodeBuilder.reflectionHashCode(x, "one", "two", "three"));
        assertEquals(INITIAL, HashCodeBuilder.reflectionHashCode(x, "one", "two", "three", "xxx"));
    }

    @Test
    void testReflectionHashCodeStringOverloads() {
        final String text = "Commons Lang";
        final int expected = INITIAL * CONSTANT + text.hashCode();
        assertEquals(expected, HashCodeBuilder.reflectionHashCode(text, true));
        assertEquals(expected, HashCodeBuilder.reflectionHashCode(text, "value"));
        assertEquals(expected, HashCodeBuilder.reflectionHashCode(text, Collections.singleton("value")));
        final int custom = 13 * 19 + text.hashCode();
        assertEquals(custom, HashCodeBuilder.reflectionHashCode(13, 19, text));
        assertEquals(custom, HashCodeBuilder.reflectionHashCode(13, 19, text, true));
        assertEquals(custom, HashCodeBuilder.reflectionHashCode(13, 19, text, true, String.class, "value"));
    }

    @ParameterizedTest
    @ValueSource(strings = { "", "abc", "Lang \u03A9" })
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testReflectionHashCodeStringUnchangedByHashCodeCache(final String text) {
        final String cached = String.valueOf(text.toCharArray());
        final String fresh = String.valueOf(text.toCharArray());
        assertNotSame(cached, fresh);
        final int expected = INITIAL * CONSTANT + cached.hashCode();
        assertTrue(EqualsBuilder.reflectionEquals(cached, fresh));
        final int actual = HashCodeBuilder.reflectionHashCode(fresh);
        assertEquals(HashCodeBuilder.reflectionHashCode(cached), actual);
        assertEquals(expected, actual);
        fresh.hashCode();
        assertEquals(actual, HashCodeBuilder.reflectionHashCode(fresh));
    }

    @Test
    void testReflectionHashCodeStringValidatesArguments() {
        assertIllegalArgumentException(() -> HashCodeBuilder.reflectionHashCode(2, 19, "abc"));
        assertIllegalArgumentException(() -> HashCodeBuilder.reflectionHashCode(13, 0, "abc"));
    }

    @Test
    @SetSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE, value = "false")
    void testReflectionHashCodeWithoutForcedAccess() {
        final TestSubObject object = new TestSubObject(1, 2, 3);
        assertEquals(INITIAL, HashCodeBuilder.reflectionHashCode(object, true));
        assertEquals(INITIAL, HashCodeBuilder.reflectionHashCode(object, "b"));
        assertEquals(INITIAL, HashCodeBuilder.reflectionHashCode(object, Collections.singleton("a")));
        assertEquals(13, HashCodeBuilder.reflectionHashCode(13, 19, object));
        assertEquals(13, HashCodeBuilder.reflectionHashCode(13, 19, object, true));
        assertEquals(13, HashCodeBuilder.reflectionHashCode(13, 19, object, true, TestObject.class, "a"));
    }

    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testReflectionHierarchyHashCode() {
        assertEquals(INITIAL * CONSTANT * CONSTANT, HashCodeBuilder.reflectionHashCode(new TestSubObject(0, 0, 0)));
        assertEquals(INITIAL * CONSTANT * CONSTANT * CONSTANT, HashCodeBuilder.reflectionHashCode(new TestSubObject(0, 0, 0), true));
        assertEquals((INITIAL * CONSTANT + 7890) * CONSTANT + 123456, HashCodeBuilder.reflectionHashCode(new TestSubObject(123456, 7890,
                0)));
        assertEquals(((INITIAL * CONSTANT + 7890) * CONSTANT + 0) * CONSTANT + 123456, HashCodeBuilder.reflectionHashCode(new TestSubObject(
                123456, 7890, 0), true));
    }

    @Test
    void testReflectionHierarchyHashCodeEx1() {
        assertIllegalArgumentException(() -> HashCodeBuilder.reflectionHashCode(0, 0, new TestSubObject(0, 0, 0), true));
    }

    @Test
    void testReflectionHierarchyHashCodeEx2() {
        assertIllegalArgumentException(() -> HashCodeBuilder.reflectionHashCode(2, 2, new TestSubObject(0, 0, 0), true));
    }

    /**
     * Test Objects pointing to each other.
     */
    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testReflectionObjectCycle() {
        final ReflectionTestCycleA a = new ReflectionTestCycleA();
        final ReflectionTestCycleB b = new ReflectionTestCycleB();
        a.b = b;
        b.a = a;

        // Used to caused:
        // java.lang.StackOverflowError
        // at java.lang.ClassLoader.getCallerClassLoader(Native Method)
        // at java.lang.Class.getDeclaredFields(Class.java:992)
        // at org.apache.commons.lang.builder.HashCodeBuilder.reflectionAppend(HashCodeBuilder.java:373)
        // at org.apache.commons.lang.builder.HashCodeBuilder.reflectionHashCode(HashCodeBuilder.java:349)
        // at org.apache.commons.lang.builder.HashCodeBuilder.reflectionHashCode(HashCodeBuilder.java:155)
        // at
        // org.apache.commons.lang.builder.HashCodeBuilderTest$ReflectionTestCycleB.hashCode(HashCodeBuilderTest.java:53)
        // at org.apache.commons.lang.builder.HashCodeBuilder.append(HashCodeBuilder.java:422)
        // at org.apache.commons.lang.builder.HashCodeBuilder.reflectionAppend(HashCodeBuilder.java:383)
        // at org.apache.commons.lang.builder.HashCodeBuilder.reflectionHashCode(HashCodeBuilder.java:349)
        // at org.apache.commons.lang.builder.HashCodeBuilder.reflectionHashCode(HashCodeBuilder.java:155)
        // at
        // org.apache.commons.lang.builder.HashCodeBuilderTest$ReflectionTestCycleA.hashCode(HashCodeBuilderTest.java:42)
        // at org.apache.commons.lang.builder.HashCodeBuilder.append(HashCodeBuilder.java:422)

        a.hashCode();
        assertTrue(HashCodeBuilder.getReflectionGuard().countReferences() == 0);
        b.hashCode();
        assertTrue(HashCodeBuilder.getReflectionGuard().countReferences() == 0);
    }

    @Test
    void testShort() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((short) 0).toHashCode());
        assertEquals(INITIAL * CONSTANT + 12345, new HashCodeBuilder(INITIAL, CONSTANT).append((short) 12345).toHashCode());
    }

    @Test
    void testShortArray() {
        assertEquals(INITIAL * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((short[]) null).toHashCode());
        final short[] obj = new short[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[0] = (short) 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
        obj[1] = (short) 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append(obj).toHashCode());
    }

    @Test
    void testShortArrayAsObject() {
        final short[] obj = new short[2];
        assertEquals(INITIAL * CONSTANT * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[0] = (short) 5;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
        obj[1] = (short) 6;
        assertEquals((INITIAL * CONSTANT + 5) * CONSTANT + 6, new HashCodeBuilder(INITIAL, CONSTANT).append((Object) obj).toHashCode());
    }

    @Test
    void testSuper() {
        final Object obj = new Object();
        assertEquals(INITIAL * CONSTANT + 19 * 41 + obj.hashCode(), new HashCodeBuilder(INITIAL, CONSTANT).appendSuper(
                new HashCodeBuilder(19, 41).append(obj).toHashCode()).toHashCode());
    }

    /**
     * Ensures LANG-520 remains true
     */
    @Test
    void testToHashCodeEqualsHashCode() {
        final HashCodeBuilder hcb = new HashCodeBuilder(INITIAL, CONSTANT).append(new Object()).append('a');
        assertEquals(hcb.toHashCode(), hcb.hashCode(),
            "hashCode() is no longer returning the same value as toHashCode() - see LANG-520");
    }

    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testToHashCodeExclude() {
        final TestObjectHashCodeExclude one = new TestObjectHashCodeExclude(1, 2);
        final TestObjectHashCodeExclude2 two = new TestObjectHashCodeExclude2(1, 2);
        assertEquals(INITIAL * CONSTANT + 2, HashCodeBuilder.reflectionHashCode(one));
        assertEquals(INITIAL, HashCodeBuilder.reflectionHashCode(two));
    }

}
