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

import java.io.Serializable;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.function.Supplier;

import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.ObjectUtils;

/**
 * Assists in implementing {@link Diffable#diff(Object)} methods.
 *
 * <p>
 * To use this class, write code as follows:
 * </p>
 *
 * <pre>{@code
 * public class Person implements Diffable<Person> {
 *   String name;
 *   int age;
 *   boolean smoker;
 *
 *   ...
 *
 *   public DiffResult<Person> diff(Person obj) {
 *     // No need for null check, as NullPointerException correct if obj is null
 *     return DiffBuilder.<Person>builder()
 *         .setLeft(this)
 *         .setRight(obj)
 *         .setStyle(ToStringStyle.SHORT_PREFIX_STYLE)
 *         .build()
 *       .append("name", this.name, obj.name)
 *       .append("age", this.age, obj.age)
 *       .append("smoker", this.smoker, obj.smoker)
 *       .build();
 *   }
 * }
 * }</pre>
 *
 * <p>
 * The configured {@link ToStringStyle} is embedded in the returned {@link DiffResult} and influences the style of the
 * {@code DiffResult.toString()} method. This style choice can be overridden by calling {@link DiffResult#toString(ToStringStyle)}.
 * </p>
 * <p>
 * See {@link ReflectionDiffBuilder} for a reflection based version of this class.
 * </p>
 *
 * @param <T> type of the left and right object.
 * @see Diffable
 * @see Diff
 * @see DiffResult
 * @see ToStringStyle
 * @see ReflectionDiffBuilder
 * @since 3.3
 */
public class DiffBuilder<T> implements Builder<DiffResult<T>> {

    /**
     * Constructs a new instance.
     *
     * @param <T> type of the left and right object.
     * @since 3.15.0
     */
    public static final class Builder<T> {

        private T left;
        private T right;
        private ToStringStyle style;
        private boolean testObjectsEquals = true;
        private String toStringFormat = TO_STRING_FORMAT;

        /**
         * Constructs a new instance.
         */
        public Builder() {
            // empty
        }

        /**
         * Builds a new configured {@link DiffBuilder}.
         *
         * @return A new configured {@link DiffBuilder}.
         */
        public DiffBuilder<T> build() {
            return new DiffBuilder<>(left, right, style, testObjectsEquals, toStringFormat);
        }

        /**
         * Sets the left object.
         *
         * @param left The left object.
         * @return {@code this} instance.
         */
        public Builder<T> setLeft(final T left) {
            this.left = left;
            return this;
        }

        /**
         * Sets the right object.
         *
         * @param right The left object.
         * @return {@code this} instance.
         */
        public Builder<T> setRight(final T right) {
            this.right = right;
            return this;
        }

        /**
         * Sets the style used to format the objects in the diff result.
         *
         * @param style The style to use, or {@code null} for {@link ToStringStyle#DEFAULT_STYLE}.
         * @return {@code this} instance.
         */
        public Builder<T> setStyle(final ToStringStyle style) {
            this.style = style;
            return this;
        }

        /**
         * Sets whether to test if left and right are the same or equal. All of the append(fieldName, left, right) methods will abort without creating a field
         * {@link Diff} if the trivially equal test is enabled and returns true. The result of this test is never changed throughout the life of this
         * {@link DiffBuilder}.
         *
         * @param testObjectsEquals If true, this will test if lhs and rhs are the same or equal. All of the append(fieldName, left, right) methods will abort
         *                          without creating a field {@link Diff} if the trivially equal test is enabled and returns true. The result of this test is
         *                          never changed throughout the life of this {@link DiffBuilder}.
         * @return {@code this} instance.
         */
        public Builder<T> setTestObjectsEquals(final boolean testObjectsEquals) {
            this.testObjectsEquals = testObjectsEquals;
            return this;
        }

        /**
         * Sets the two-argument format string for {@link String#format(String, Object...)}, for example {@code "%s differs from %s"}.
         *
         * @param toStringFormat {@code null} uses the default.
         * @return {@code this} instance.
         */
        public Builder<T> setToStringFormat(final String toStringFormat) {
            this.toStringFormat = toStringFormat != null ? toStringFormat : TO_STRING_FORMAT;
            return this;
        }
    }

    /**
     * Holds the prefixed name and values passed to the append overloads. One instance serves all fields of a nested result.
     */
    private static final class NestedField {
        private Object left;
        private String name;
        private Object right;
    }

    private static final class SDiff<T> extends Diff<T> {

        private static final long serialVersionUID = 1L;
        private final SerializableSupplier<T> leftSupplier;
        private final SerializableSupplier<T> rightSupplier;

        private SDiff(final String fieldName, final SerializableSupplier<T> leftSupplier, final SerializableSupplier<T> rightSupplier, final Class<T> type) {
            super(fieldName, type);
            this.leftSupplier = Objects.requireNonNull(leftSupplier, "leftSupplier");
            this.rightSupplier = Objects.requireNonNull(rightSupplier, "rightSupplier");
        }

        @Override
        public T getLeft() {
            return leftSupplier.get();
        }

        @Override
        public T getRight() {
            return rightSupplier.get();
        }

    }

    /**
     * Private interface while we still have to support serialization.
     *
     * @param <T> The type of results supplied by this supplier.
     */
    private interface SerializableSupplier<T> extends Supplier<T>, Serializable {
        // empty
    }

    static final String TO_STRING_FORMAT = "%s differs from %s";

    /**
     * Guards the initial equality check independently because {@code equals()} may use {@link ReflectionDiffBuilder} to compare the same pair.
     */
    private static final CycleGuard.ForPairs EQUALS_GUARD = CycleGuard.ofPairs();

    /**
     * Constructs a new {@link Builder}.
     *
     * @param <T> type of the left and right object.
     * @return A new {@link Builder}.
     * @since 3.15.0
     */
    public static <T> Builder<T> builder() {
        return new Builder<>();
    }

    /**
     * Tests {@link Objects#equals(Object, Object)} unless an initial equality check for this pair is already in progress.
     *
     * @param left  the left object.
     * @param right the right object.
     * @return whether the objects are equal or already being tested for equality.
     */
    private static boolean equalsGuarded(final Object left, final Object right) {
        final Object[] path = EQUALS_GUARD.path();
        final int level = EQUALS_GUARD.enter(path, left, right);
        if (level == CycleGuard.CYCLE) {
            return true;
        }
        try {
            return Objects.equals(left, right);
        } finally {
            EQUALS_GUARD.exit(path, level, left, right);
        }
    }

    /**
     * Gets the cycle guard for initial equality checks, for tests.
     *
     * @return the cycle guard.
     */
    static CycleGuard.ForPairs getEqualsGuard() {
        return EQUALS_GUARD;
    }

    private final List<Diff<?>> diffs;
    private final boolean equals;
    private final T left;

    /**
     * The nested difference currently being appended, or {@code null} during ordinary comparisons.
     */
    private NestedField nestedField;

    private final T right;
    private final ToStringStyle style;

    private final String toStringFormat;

    /**
     * Constructs a builder for the specified objects with the specified style.
     *
     * <p>
     * If {@code lhs == rhs} or {@code lhs.equals(rhs)} then the builder will not evaluate any calls to {@code append(...)} and will return an empty
     * {@link DiffResult} when {@link #build()} is executed.
     * </p>
     *
     * <p>
     * This delegates to {@link #DiffBuilder(Object, Object, ToStringStyle, boolean)} with the testTriviallyEqual flag enabled.
     * </p>
     *
     * @param left  {@code this} object.
     * @param right The object to diff against.
     * @param style The style to use when outputting the objects, {@code null} uses the default.
     * @throws NullPointerException Thrown if {@code lhs} or {@code rhs} is {@code null}.
     * @deprecated Use {@link Builder}.
     */
    @Deprecated
    public DiffBuilder(final T left, final T right, final ToStringStyle style) {
        this(left, right, style, true);
    }

    /**
     * Constructs a builder for the specified objects with the specified style.
     *
     * <p>
     * If {@code lhs == rhs} or {@code lhs.equals(rhs)} then the builder will not evaluate any calls to {@code append(...)} and will return an empty
     * {@link DiffResult} when {@link #build()} is executed.
     * </p>
     *
     * @param left              {@code this} object.
     * @param right             The object to diff against.
     * @param style             The style to use when outputting the objects, {@code null} uses the default.
     * @param testObjectsEquals If true, this will test if lhs and rhs are the same or equal. All of the append(fieldName, lhs, rhs) methods will abort without
     *                          creating a field {@link Diff} if the trivially equal test is enabled and returns true. The result of this test is never changed
     *                          throughout the life of this {@link DiffBuilder}.
     * @throws NullPointerException Thrown if {@code lhs} or {@code rhs} is {@code null}.
     * @since 3.4
     * @deprecated Use {@link Builder}.
     */
    @Deprecated
    public DiffBuilder(final T left, final T right, final ToStringStyle style, final boolean testObjectsEquals) {
        this(left, right, style, testObjectsEquals, TO_STRING_FORMAT);
    }

    private DiffBuilder(final T left, final T right, final ToStringStyle style, final boolean testObjectsEquals, final String toStringFormat) {
        this.left = Objects.requireNonNull(left, "left");
        this.right = Objects.requireNonNull(right, "right");
        this.diffs = new ArrayList<>();
        this.toStringFormat = toStringFormat;
        this.style = style != null ? style : ToStringStyle.DEFAULT_STYLE;
        this.equals = testObjectsEquals && (left == right || equalsGuarded(left, right));
    }

    private <F> DiffBuilder<T> add(final String fieldName, final SerializableSupplier<F> left, final SerializableSupplier<F> right, final Class<F> type) {
        diffs.add(new SDiff<>(fieldName, left, right, type));
        return this;
    }

    /**
     * Tests if two {@code boolean}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code boolean}.
     * @param rhs       The right-hand side {@code boolean}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final boolean lhs, final boolean rhs) {
        return skipField(fieldName) || lhs == rhs ? this : add(fieldName, () -> Boolean.valueOf(lhs), () -> Boolean.valueOf(rhs), Boolean.class);
    }

    /**
     * Tests if two {@code boolean[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code boolean[]}.
     * @param rhs       The right-hand side {@code boolean[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final boolean[] lhs, final boolean[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Boolean[].class);
    }

    /**
     * Tests if two {@code byte}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code byte}.
     * @param rhs       The right-hand side {@code byte}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final byte lhs, final byte rhs) {
        return skipField(fieldName) || lhs == rhs ? this : add(fieldName, () -> Byte.valueOf(lhs), () -> Byte.valueOf(rhs), Byte.class);
    }

    /**
     * Tests if two {@code byte[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code byte[]}.
     * @param rhs       The right-hand side {@code byte[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final byte[] lhs, final byte[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Byte[].class);
    }

    /**
     * Tests if two {@code char}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code char}.
     * @param rhs       The right-hand side {@code char}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final char lhs, final char rhs) {
        return skipField(fieldName) || lhs == rhs ? this : add(fieldName, () -> Character.valueOf(lhs), () -> Character.valueOf(rhs), Character.class);
    }

    /**
     * Tests if two {@code char[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code char[]}.
     * @param rhs       The right-hand side {@code char[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final char[] lhs, final char[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Character[].class);
    }

    /**
     * Appends differences from another {@link DiffResult}, prefixing each nested field name with {@code fieldName} and a dot.
     *
     * <p>
     * Unless this builder's initial equality check found the objects equal, this method reads the nested values at append time without comparing them
     * again. It retains each recorded difference even if the values have since become equal. When appending a result from this builder, it copies only
     * the differences present at the start of the call.
     * </p>
     *
     * <pre>{@code
     * public class Person implements Diffable<Person> {
     *   String name;
     *   Address address; // implements Diffable<Address>
     *
     *   ...
     *
     *   public DiffResult<Person> diff(Person obj) {
     *     return DiffBuilder.<Person>builder()
     *         .setLeft(this)
     *         .setRight(obj)
     *         .setStyle(ToStringStyle.SHORT_PREFIX_STYLE)
     *         .build()
     *       .append("name", this.name, obj.name)
     *       .append("address", this.address.diff(obj.address))
     *       .build();
     *   }
     * }
     * }
     * </pre>
     *
     * @param fieldName  The field name.
     * @param diffResult The {@link DiffResult} to append.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null} or diffResult is {@code null}.
     * @since 3.5
     */
    public DiffBuilder<T> append(final String fieldName, final DiffResult<?> diffResult) {
        final boolean skip = skipField(fieldName);
        Objects.requireNonNull(diffResult, "diffResult");
        if (skip) {
            return this;
        }
        final List<Diff<?>> nestedDiffs = diffResult.getDiffs();
        // A result built by this builder shares its list, so only visit the original entries.
        final int size = nestedDiffs.size();
        if (size == 0) {
            return this;
        }
        final NestedField previous = nestedField;
        final NestedField current = new NestedField();
        for (int i = 0; i < size; i++) {
            final Diff<?> diff = nestedDiffs.get(i);
            current.name = fieldName + "." + diff.getFieldName();
            current.left = diff.getLeft();
            current.right = diff.getRight();
            // Preserve append overrides, including those that append another nested result.
            nestedField = current;
            try {
                append(current.name, current.left, current.right);
            } finally {
                nestedField = previous;
            }
        }
        return this;
    }

    /**
     * Tests if two {@code double}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code double}.
     * @param rhs       The right-hand side {@code double}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final double lhs, final double rhs) {
        return skipField(fieldName) || Double.doubleToLongBits(lhs) == Double.doubleToLongBits(rhs) ? this
                : add(fieldName, () -> Double.valueOf(lhs), () -> Double.valueOf(rhs), Double.class);
    }

    /**
     * Tests if two {@code double[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code double[]}.
     * @param rhs       The right-hand side {@code double[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final double[] lhs, final double[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Double[].class);
    }

    /**
     * Test if two {@code float}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code float}.
     * @param rhs       The right-hand side {@code float}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final float lhs, final float rhs) {
        return skipField(fieldName) || Float.floatToIntBits(lhs) == Float.floatToIntBits(rhs) ? this
                : add(fieldName, () -> Float.valueOf(lhs), () -> Float.valueOf(rhs), Float.class);
    }

    /**
     * Tests if two {@code float[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code float[]}.
     * @param rhs       The right-hand side {@code float[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final float[] lhs, final float[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Float[].class);
    }

    /**
     * Tests if two {@code int}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code int}.
     * @param rhs       The right-hand side {@code int}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final int lhs, final int rhs) {
        return skipField(fieldName) || lhs == rhs ? this : add(fieldName, () -> Integer.valueOf(lhs), () -> Integer.valueOf(rhs), Integer.class);
    }

    /**
     * Tests if two {@code int[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code int[]}.
     * @param rhs       The right-hand side {@code int[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final int[] lhs, final int[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Integer[].class);
    }

    /**
     * Tests if two {@code long}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code long}.
     * @param rhs       The right-hand side {@code long}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final long lhs, final long rhs) {
        return skipField(fieldName) || lhs == rhs ? this : add(fieldName, () -> Long.valueOf(lhs), () -> Long.valueOf(rhs), Long.class);
    }

    /**
     * Tests if two {@code long[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code long[]}.
     * @param rhs       The right-hand side {@code long[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final long[] lhs, final long[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Long[].class);
    }

    /**
     * Tests if two {@link Object}s are equal.
     *
     * <p>
     * Arrays of the same primitive type are compared using the corresponding array overload. Two reference arrays are compared using
     * {@link #append(String, Object[], Object[])}, even when their component types differ. An array paired with {@code null} also uses the corresponding
     * array overload. Reference-array comparisons are shallow: nested arrays are compared by identity. Differences produced by primitive-array overloads
     * contain boxed arrays.
     * </p>
     *
     * <p>
     * Other combinations, including incompatible array types and array/non-array pairs, are compared using {@link Objects#equals(Object, Object)}.
     * Differences for these combinations retain the original values.
     * </p>
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@link Object}.
     * @param rhs       The right-hand side {@link Object}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final Object lhs, final Object rhs) {
        if (skipField(fieldName) || lhs == rhs) {
            return this;
        }
        // At least one value is non-null, as lhs != rhs.
        final Object test = lhs != null ? lhs : rhs;
        // Primitive arrays must have the same type; all reference arrays can use the Object[] overload.
        if (ObjectUtils.isArray(test) && (lhs == null || rhs == null || lhs.getClass() == rhs.getClass()
                || lhs instanceof Object[] && rhs instanceof Object[])) {
            if (test instanceof boolean[]) {
                return append(fieldName, (boolean[]) lhs, (boolean[]) rhs);
            }
            if (test instanceof byte[]) {
                return append(fieldName, (byte[]) lhs, (byte[]) rhs);
            }
            if (test instanceof char[]) {
                return append(fieldName, (char[]) lhs, (char[]) rhs);
            }
            if (test instanceof double[]) {
                return append(fieldName, (double[]) lhs, (double[]) rhs);
            }
            if (test instanceof float[]) {
                return append(fieldName, (float[]) lhs, (float[]) rhs);
            }
            if (test instanceof int[]) {
                return append(fieldName, (int[]) lhs, (int[]) rhs);
            }
            if (test instanceof long[]) {
                return append(fieldName, (long[]) lhs, (long[]) rhs);
            }
            if (test instanceof short[]) {
                return append(fieldName, (short[]) lhs, (short[]) rhs);
            }
            return append(fieldName, (Object[]) lhs, (Object[]) rhs);
        }
        // Compare non-arrays and arrays with incompatible types as objects.
        return !isNestedField(fieldName, lhs, rhs) && Objects.equals(lhs, rhs) ? this : add(fieldName, () -> lhs, () -> rhs, Object.class);
    }

    /**
     * Tests if two {@code Object[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code Object[]}.
     * @param rhs       The right-hand side {@code Object[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final Object[] lhs, final Object[] rhs) {
        if (skipField(fieldName)) {
            return this;
        }
        return !isNestedField(fieldName, lhs, rhs) && Arrays.equals(lhs, rhs) ? this : add(fieldName, () -> lhs, () -> rhs, Object[].class);
    }

    /**
     * Tests if two {@code short}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code short}.
     * @param rhs       The right-hand side {@code short}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final short lhs, final short rhs) {
        return skipField(fieldName) || lhs == rhs ? this : add(fieldName, () -> Short.valueOf(lhs), () -> Short.valueOf(rhs), Short.class);
    }

    /**
     * Tests if two {@code short[]}s are equal.
     *
     * @param fieldName The field name.
     * @param lhs       The left-hand side {@code short[]}.
     * @param rhs       The right-hand side {@code short[]}.
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if field name is {@code null}.
     */
    public DiffBuilder<T> append(final String fieldName, final short[] lhs, final short[] rhs) {
        return skipField(fieldName) || Arrays.equals(lhs, rhs) ? this
                : add(fieldName, () -> ArrayUtils.toObject(lhs), () -> ArrayUtils.toObject(rhs), Short[].class);
    }

    /**
     * Builds a {@link DiffResult} based on the differences appended to this builder.
     *
     * @return A {@link DiffResult} containing the differences between the two objects.
     */
    @Override
    public DiffResult<T> build() {
        return new DiffResult<>(left, right, diffs, style, toStringFormat);
    }

    /**
     * Gets the left object.
     *
     * @return The left object.
     */
    T getLeft() {
        return left;
    }

    /**
     * Gets the number of differences recorded so far.
     *
     * @return the number of differences.
     */
    int getNumberOfDiffs() {
        return diffs.size();
    }

    /**
     * Gets the right object.
     *
     * @return The right object.
     */
    T getRight() {
        return right;
    }

    /**
     * Checks for the same field name and identical value references so an override can compare other fields or substitute values.
     *
     * @param fieldName the field name.
     * @param lhs the left value.
     * @param rhs the right value.
     * @return whether this is the current nested difference.
     */
    private boolean isNestedField(final String fieldName, final Object lhs, final Object rhs) {
        return nestedField != null && nestedField.left == lhs && nestedField.right == rhs && fieldName.equals(nestedField.name);
    }

    /**
     * Tests whether the initial equality check found the objects equal.
     *
     * @return the cached result, or {@code false} if the check was disabled.
     */
    boolean isTriviallyEqual() {
        return equals;
    }

    /**
     * Removes differences appended during a failed reflection diff.
     *
     * @param index the number of differences to retain.
     */
    void removeDiffsFrom(final int index) {
        if (index < diffs.size()) {
            diffs.subList(index, diffs.size()).clear();
        }
    }

    /**
     * Validates the field name even when the initial equality check found the objects equal.
     *
     * @param fieldName the field name.
     * @return whether to skip comparing this field.
     * @throws NullPointerException if the field name is {@code null}.
     */
    private boolean skipField(final String fieldName) {
        Objects.requireNonNull(fieldName, "fieldName");
        return equals;
    }

}
