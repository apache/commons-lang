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

import java.lang.reflect.Array;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;

import org.apache.commons.lang3.ObjectUtils;

/**
 * Assists in implementing {@link Comparable#compareTo(Object)} methods.
 *
 * <p>
 * It is consistent with {@code equals(Object)} and
 * {@code hashCode()} built with {@link EqualsBuilder} and
 * {@link HashCodeBuilder}.
 * </p>
 *
 * <p>
 * Two Objects that compare equal using {@code equals(Object)} should normally
 * also compare equal using {@code compareTo(Object)}.
 * </p>
 *
 * <p>
 * All relevant fields should be included in the calculation of the
 * comparison. Derived fields may be ignored. The same fields, in the same
 * order, should be used in both {@code compareTo(Object)} and
 * {@code equals(Object)}.
 * </p>
 *
 * <p>
 * To use this class write code as follows:
 * </p>
 *
 * <pre>
 * public class MyClass {
 *   String field1;
 *   int field2;
 *   boolean field3;
 *
 *   ...
 *
 *   public int compareTo(Object o) {
 *     MyClass myClass = (MyClass) o;
 *     return new CompareToBuilder()
 *       .appendSuper(super.compareTo(o)
 *       .append(this.field1, myClass.field1)
 *       .append(this.field2, myClass.field2)
 *       .append(this.field3, myClass.field3)
 *       .toComparison();
 *   }
 * }
 * </pre>
 *
 * <p>
 * Values are compared in the order they are appended to the builder. If any comparison returns
 * a non-zero result, then that value will be the result returned by {@code toComparison()} and all
 * subsequent comparisons are skipped.
 * </p>
 *
 * <p>
 * Alternatively, the {@link #reflectionCompare(Object, Object) reflectionCompare} methods use reflection to determine which fields to compare.
 * By default, they call {@link java.lang.reflect.AccessibleObject#setAccessible(boolean) setAccessible(true)} to access private fields.
 * This requires the appropriate permissions and is slower than appending explicitly.
 * With forced access disabled, only public fields readable under normal Java access checks are compared.
 * </p>
 *
 * <p>
 * Each call to {@code reflectionCompare} reads the {@code "AbstractReflection.forceAccessible"} system property when it reaches the first field to compare.
 * It uses that setting for the rest of the comparison, including inherited fields. See {@link AbstractReflection.AbstractBuilder#setForceAccessible(boolean)} for details on
 * how the property controls field access.
 * </p>
 *
 * <p>
 * A typical implementation of {@code compareTo(Object)} using
 * {@code reflectionCompare} looks like:
 * </p>

 * <pre>
 * public int compareTo(Object o) {
 *   return CompareToBuilder.reflectionCompare(this, o);
 * }
 * </pre>
 *
 * <p>
 * The reflective methods compare object fields in the order returned by
 * {@link Class#getDeclaredFields()}. The fields of the class are compared first, followed by those
 * of its parent classes (in order from the bottom to the top of the class hierarchy).
 * </p>
 *
 * @see Comparable
 * @see Object#equals(Object)
 * @see Object#hashCode()
 * @see EqualsBuilder
 * @see HashCodeBuilder
 * @see AbstractReflection.AbstractBuilder#setForceAccessible(boolean)
 * @since 1.0
 */
public class CompareToBuilder extends AbstractReflection implements Builder<Integer> {

    /**
     * Builds instances of CompareToBuilder.
     */
    public static class Builder extends AbstractBuilder<Builder> {

        /**
         * Constructs a new Builder instance.
         */
        private Builder() {
            // empty
        }

        @Override
        public CompareToBuilder get() {
            return new CompareToBuilder(this);
        }

    }

    /**
     * Tracks comparators by identity only when a comparator delegates the same pair back to a builder.
     */
    private static final class Delegation {
        private final List<Comparator<?>> active = new ArrayList<>();
        private boolean limitReached;

        /**
         * Starts a path with the original comparator.
         *
         * @param comparator the original comparator, or null for natural ordering.
         */
        Delegation(final Comparator<?> comparator) {
            active.add(comparator);
        }

        /**
         * Enters a new delegate unless it is already active or keeps creating new instances of the same class.
         *
         * @param comparator the delegate, or null for natural ordering.
         * @return whether to perform the comparison.
         */
        boolean enter(final Comparator<?> comparator) {
            final boolean checkClass = comparator != null && (limitReached || active.size() > MAX_DELEGATIONS);
            for (int i = 0; i < active.size(); i++) {
                final Comparator<?> previous = active.get(i);
                if (previous == comparator) {
                    return false;
                }
                if (checkClass && previous != null && previous.getClass() == comparator.getClass()) {
                    // Suppress repeated branches while unwinding, but still let another comparator decide the order.
                    limitReached = true;
                    return false;
                }
            }
            active.add(comparator);
            return true;
        }

        /**
         * Releases the last delegate.
         */
        void exit() {
            active.remove(active.size() - 1);
        }
    }

    /**
     * Tracks operand pairs independently of comparator instances so a cycle through different pairs is cut on the first repeated pair.
     */
    private static final CycleGuard.ForPairs CYCLE_GUARD = CycleGuard.ofPairs();

    /**
     * A comparator may create a new wrapper on every recursive call. Limit repeated comparator classes only for direct delegations of the same pair.
     */
    private static final int MAX_DELEGATIONS = 32;

    /**
     * The current left operand, right operand, initial comparator and optional delegation stack, in that order.
     * Between calls the thread retains only an empty JDK array.
     */
    private static final ThreadLocal<Object[]> CURRENT = ThreadLocal.withInitial(() -> new Object[4]);

    /**
     * Constructs a new Builder.
     *
     * @return A new Builder.
     */
    public static Builder builder() {
        return new Builder();
    }

    /**
     * Gets the cycle guard of this class, for tests.
     *
     * @return the cycle guard of this class.
     */
    static CycleGuard.ForPairs getCycleGuard() {
        return CYCLE_GUARD;
    }

    /**
     * Compares two {@link Object}s via reflection.
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks are compared.
     * </p>
     * <ul>
     * <li>Static fields will not be compared</li>
     * <li>Transient members will be not be compared, as they are likely derived fields</li>
     * <li>Superclass fields will be compared</li>
     * </ul>
     * <p>
     * If both {@code lhs} and {@code rhs} are {@code null}, they are considered equal.
     * </p>
     *
     * @param lhs left-hand side object.
     * @param rhs right-hand side object.
     * @return A negative integer, zero, or a positive integer as {@code lhs} is less than, equal to, or greater than {@code rhs}.
     * @throws NullPointerException Thrown if either (but not both) parameters are {@code null}.
     * @throws ClassCastException   Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     */
    public static int reflectionCompare(final Object lhs, final Object rhs) {
        return reflectionCompare(lhs, rhs, false, null);
    }

    /**
     * Compares two {@link Object}s via reflection.
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks are compared.
     * </p>
     * <ul>
     * <li>Static fields will not be compared</li>
     * <li>If {@code compareTransients} is {@code true}, compares transient members. Otherwise ignores them, as they are likely derived fields.</li>
     * <li>Superclass fields will be compared</li>
     * </ul>
     * <p>
     * If both {@code lhs} and {@code rhs} are {@code null}, they are considered equal.
     * </p>
     *
     * @param lhs               left-hand side object.
     * @param rhs               right-hand side object.
     * @param compareTransients whether to compare transient fields.
     * @return A negative integer, zero, or a positive integer as {@code lhs} is less than, equal to, or greater than {@code rhs}.
     * @throws NullPointerException Thrown if either {@code lhs} or {@code rhs} (but not both) is {@code null}.
     * @throws ClassCastException   Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     */
    public static int reflectionCompare(final Object lhs, final Object rhs, final boolean compareTransients) {
        return reflectionCompare(lhs, rhs, compareTransients, null);
    }

    /**
     * Compares two {@link Object}s via reflection.
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks are compared.
     * </p>
     * <ul>
     * <li>Static fields will not be compared</li>
     * <li>If the {@code compareTransients} is {@code true}, compares transient members. Otherwise ignores them, as they are likely derived fields.</li>
     * <li>Compares superclass fields up to and including {@code reflectUpToClass}. If {@code reflectUpToClass} is {@code null}, compares all superclass
     * fields.</li>
     * </ul>
     * <p>
     * If both {@code lhs} and {@code rhs} are {@code null}, they are considered equal.
     * </p>
     *
     * @param lhs               left-hand side object.
     * @param rhs               right-hand side object.
     * @param compareTransients whether to compare transient fields.
     * @param reflectUpToClass  last superclass for which fields are compared.
     * @param excludeFields     fields to exclude.
     * @return A negative integer, zero, or a positive integer as {@code lhs} is less than, equal to, or greater than {@code rhs}.
     * @throws NullPointerException Thrown if either {@code lhs} or {@code rhs} (but not both) is {@code null}.
     * @throws ClassCastException   Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     * @since 2.2 (2.0 as {@code reflectionCompare(Object, Object, boolean, Class)}).
     */
    public static int reflectionCompare(
        final Object lhs,
        final Object rhs,
        final boolean compareTransients,
        final Class<?> reflectUpToClass,
        final String... excludeFields) {
        if (lhs == rhs) {
            return 0;
        }
        Objects.requireNonNull(lhs, "lhs");
        Objects.requireNonNull(rhs, "rhs");
        final Class<?> lhsClass = lhs.getClass();
        if (!lhsClass.isInstance(rhs)) {
            throw new ClassCastException();
        }
        final CompareToBuilder builder = new CompareToBuilder();
        final Reflection values = new Reflection();
        for (Class<?> clazz = lhsClass; clazz != null; clazz = nextSuperclass(clazz, reflectUpToClass)) {
            for (final Field field : clazz.getDeclaredFields()) {
                if (!acceptField(field, compareTransients, excludeFields) || !values.read(builder, field, lhs, rhs)) {
                    continue;
                }
                final int result = builder.append(values.left, values.right).toComparison();
                if (result != 0) {
                    return result;
                }
            }
        }
        return 0;
    }

    /**
     * Compares two {@link Object}s via reflection.
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks are compared.
     * </p>
     * <ul>
     * <li>Static fields will not be compared</li>
     * <li>If {@code compareTransients} is {@code true}, compares transient members. Otherwise ignores them, as they are likely derived fields.</li>
     * <li>Superclass fields will be compared</li>
     * </ul>
     * <p>
     * If both {@code lhs} and {@code rhs} are {@code null}, they are considered equal.
     * </p>
     *
     * @param lhs           left-hand side object.
     * @param rhs           right-hand side object.
     * @param excludeFields Collection of String fields to exclude.
     * @return A negative integer, zero, or a positive integer as {@code lhs} is less than, equal to, or greater than {@code rhs}.
     * @throws NullPointerException Thrown if either {@code lhs} or {@code rhs} (but not both) is {@code null}.
     * @throws ClassCastException   Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     * @since 2.2
     */
    public static int reflectionCompare(final Object lhs, final Object rhs, final Collection<String> excludeFields) {
        return reflectionCompare(lhs, rhs, toNoNullStringArray(excludeFields));
    }

    /**
     * Compares two {@link Object}s via reflection.
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks are compared.
     * </p>
     * <ul>
     * <li>Static fields will not be compared</li>
     * <li>If {@code compareTransients} is {@code true}, compares transient members. Otherwise ignores them, as they are likely derived fields.</li>
     * <li>Superclass fields will be compared</li>
     * </ul>
     * <p>
     * If both {@code lhs} and {@code rhs} are {@code null}, they are considered equal.
     * </p>
     *
     * @param lhs           left-hand side object.
     * @param rhs           right-hand side object.
     * @param excludeFields array of fields to exclude.
     * @return A negative integer, zero, or a positive integer as {@code lhs} is less than, equal to, or greater than {@code rhs}.
     * @throws NullPointerException Thrown if either {@code lhs} or {@code rhs} (but not both) is {@code null}.
     * @throws ClassCastException   Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     * @since 2.2
     */
    public static int reflectionCompare(final Object lhs, final Object rhs, final String... excludeFields) {
        return reflectionCompare(lhs, rhs, false, null, excludeFields);
    }

    /**
     * Current state of the comparison as appended fields are checked.
     */
    private int comparison;

    /**
     * Constructor for CompareToBuilder.
     * <p>
     * Starts off assuming that the objects are equal. Multiple calls are then made to the various append methods, followed by a call to {@link #toComparison}
     * to get the result.
     * </p>
     */
    public CompareToBuilder() {
        this(builder());
    }

    private CompareToBuilder(final Builder builder) {
        super(builder);
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code booleans}s.
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final boolean lhs, final boolean rhs) {
        return isDecided() ? this : setComparison(Boolean.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code boolean} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(boolean, boolean)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final boolean[] lhs, final boolean[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code byte}s.
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final byte lhs, final byte rhs) {
        return isDecided() ? this : setComparison(Byte.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code byte} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(byte, byte)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final byte[] lhs, final byte[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code char}s.
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final char lhs, final char rhs) {
        return isDecided() ? this : setComparison(Character.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code char} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(char, char)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final char[] lhs, final char[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code double}s.
     * <p>
     * This handles NaNs, Infinities, and {@code -0.0}.
     * </p>
     * <p>
     * It is compatible with the hash code generated by {@link HashCodeBuilder}.
     * </p>
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final double lhs, final double rhs) {
        return isDecided() ? this : setComparison(Double.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code double} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(double, double)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final double[] lhs, final double[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code float}s.
     * <p>
     * This handles NaNs, Infinities, and {@code -0.0}.
     * </p>
     * <p>
     * It is compatible with the hash code generated by {@link HashCodeBuilder}.
     * </p>
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final float lhs, final float rhs) {
        return isDecided() ? this : setComparison(Float.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code float} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(float, float)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final float[] lhs, final float[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code int}s.
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final int lhs, final int rhs) {
        return isDecided() ? this : setComparison(Integer.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code int} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(int, int)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final int[] lhs, final int[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code long}s.
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final long lhs, final long rhs) {
        return isDecided() ? this : setComparison(Long.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code long} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(long, long)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final long[] lhs, final long[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Appends to the {@code builder} the comparison of two {@link Object}s.
     * <ol>
     * <li>Check if {@code lhs == rhs}</li>
     * <li>Check if either {@code lhs} or {@code rhs} is {@code null}, a {@code null} object is less than a non-{@code null} object</li>
     * <li>Check the object contents</li>
     * </ol>
     * <p>
     * {@code lhs} must either be an array or implement {@link Comparable}.
     * </p>
     *
     * @param lhs left-hand side object.
     * @param rhs right-hand side object.
     * @return {@code this} instance.
     * @throws ClassCastException Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     */
    public CompareToBuilder append(final Object lhs, final Object rhs) {
        return append(lhs, rhs, null);
    }

    /**
     * Appends to the {@code builder} the comparison of two {@link Object}s.
     * <ol>
     * <li>Check if {@code lhs == rhs}</li>
     * <li>Check if either {@code lhs} or {@code rhs} is {@code null}, a {@code null} object is less than a non-{@code null} object</li>
     * <li>Check the object contents</li>
     * </ol>
     * <p>
     * If {@code lhs} is an array, array comparison methods will be used. Otherwise {@code comparator} will be used to compare the objects. If
     * {@code comparator} is {@code null}, {@code lhs} must implement {@link Comparable} instead.
     * </p>
     * <p>
     * A comparator may delegate the same pair directly to another comparator or to natural ordering. The builder skips a repeated pair in either order
     * if the same comparator is already active or the comparison has traversed another pair. To handle recursive calls that create a new comparator
     * each time, after {@value #MAX_DELEGATIONS} nested delegations the builder also skips a comparator whose class is already active for that pair.
     * </p>
     *
     * @param lhs        left-hand side object.
     * @param rhs        right-hand side object.
     * @param comparator {@link Comparator} used to compare the objects, {@code null} means treat lhs as {@link Comparable}
     * @return {@code this} instance.
     * @throws ClassCastException Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     * @since 2.0
     */
    public CompareToBuilder append(final Object lhs, final Object rhs, final Comparator<?> comparator) {
        if (!checkReferences(lhs, rhs)) {
            return this;
        }
        if (lhs instanceof Object[] && rhs instanceof Object[]) {
            // Let the array overload register the pair exactly once, including when called directly.
            append((Object[]) lhs, (Object[]) rhs, comparator);
            return this;
        }
        return appendGuarded(lhs, rhs, comparator);
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@link Object} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a short length array is less than a long length array</li>
     * <li>Check array contents element by element using {@link #append(Object, Object, Comparator)}</li>
     * </ol>
     * <p>
     * This method delegates to {@link #append(Object[], Object[], Comparator)} with natural ordering.
     * </p>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     * @throws ClassCastException Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     */
    public CompareToBuilder append(final Object[] lhs, final Object[] rhs) {
        return append(lhs, rhs, null);
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@link Object} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a short length array is less than a long length array</li>
     * <li>Check array contents element by element using {@link #append(Object, Object, Comparator)}</li>
     * </ol>
     * <p>
     * This method also compares multidimensional, ragged, and mixed-type arrays. If a comparison encounters the same pair of arrays again in either
     * order on the current path, it skips that pair and continues with the remaining elements. Direct comparator delegation follows the rules of
     * {@link #append(Object, Object, Comparator)}.
     * </p>
     *
     * @param lhs        left-hand side array.
     * @param rhs        right-hand side array.
     * @param comparator {@link Comparator} to use to compare the array elements, {@code null} means to treat {@code lhs} elements as {@link Comparable}.
     * @return {@code this} instance.
     * @throws ClassCastException Thrown if {@code rhs} is not assignment-compatible with {@code lhs}.
     * @since 2.0
     */
    public CompareToBuilder append(final Object[] lhs, final Object[] rhs, final Comparator<?> comparator) {
        return checkArrays(lhs, rhs) == 0 ? this : appendGuarded(lhs, rhs, comparator);
    }

    /**
     * Appends to the {@code builder} the comparison of two {@code short}s.
     *
     * @param lhs left-hand side value.
     * @param rhs right-hand side value.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final short lhs, final short rhs) {
        return isDecided() ? this : setComparison(Short.compare(lhs, rhs));
    }

    /**
     * Appends to the {@code builder} the deep comparison of two {@code short} arrays.
     * <ol>
     * <li>Check if arrays are the same using {@code ==}</li>
     * <li>Check if for {@code null}, {@code null} is less than non-{@code null}</li>
     * <li>Check array length, a shorter length array is less than a longer length array</li>
     * <li>Check array contents element by element using {@link #append(short, short)}</li>
     * </ol>
     *
     * @param lhs left-hand side array.
     * @param rhs right-hand side array.
     * @return {@code this} instance.
     */
    public CompareToBuilder append(final short[] lhs, final short[] rhs) {
        final int length = checkArrays(lhs, rhs);
        for (int i = 0; i < length && comparison == 0; i++) {
            append(lhs[i], rhs[i]);
        }
        return this;
    }

    /**
     * Compares arrays already on the comparison path. The object array overload has already checked the lengths of reference arrays.
     *
     * @param lhs the left-hand array.
     * @param rhs the right-hand array.
     * @param comparator the comparator for reference array elements, or {@code null} for natural ordering.
     */
    private void appendArray(final Object lhs, final Object rhs, final Comparator<?> comparator) {
        if (lhs instanceof Object[]) {
            final Object[] left = (Object[]) lhs;
            final Object[] right = (Object[]) rhs;
            for (int i = 0; i < left.length && comparison == 0; i++) {
                append(left[i], right[i], comparator);
            }
        } else if (lhs instanceof long[]) {
            append((long[]) lhs, (long[]) rhs);
        } else if (lhs instanceof int[]) {
            append((int[]) lhs, (int[]) rhs);
        } else if (lhs instanceof short[]) {
            append((short[]) lhs, (short[]) rhs);
        } else if (lhs instanceof char[]) {
            append((char[]) lhs, (char[]) rhs);
        } else if (lhs instanceof byte[]) {
            append((byte[]) lhs, (byte[]) rhs);
        } else if (lhs instanceof double[]) {
            append((double[]) lhs, (double[]) rhs);
        } else if (lhs instanceof float[]) {
            append((float[]) lhs, (float[]) rhs);
        } else {
            append((boolean[]) lhs, (boolean[]) rhs);
        }
    }

    /**
     * Compares a pair, allowing direct delegation to a different comparator for the same operands.
     *
     * @param lhs the non-null left-hand object.
     * @param rhs the non-null right-hand object.
     * @param comparator the comparator for non-array values, or {@code null} for natural ordering.
     * @return this builder.
     */
    private CompareToBuilder appendGuarded(final Object lhs, final Object rhs, final Comparator<?> comparator) {
        final Object[] current = CURRENT.get();
        final Object[] path = CYCLE_GUARD.path();
        final int level = CYCLE_GUARD.enter(path, lhs, rhs);
        if (level == CycleGuard.CYCLE) {
            if (current[2] == comparator || !CycleGuard.isSamePair(current[0], current[1], lhs, rhs)) {
                return this;
            }
            if (current[3] == null) {
                current[3] = new Delegation((Comparator<?>) current[2]);
            }
            final Delegation delegation = (Delegation) current[3];
            if (!delegation.enter(comparator)) {
                return this;
            }
            try {
                return appendValue(lhs, rhs, comparator);
            } finally {
                delegation.exit();
            }
        }
        final Object previousLeft = current[0];
        final Object previousRight = current[1];
        final Object previousComparator = current[2];
        final Object previousDelegation = current[3];
        current[0] = lhs;
        current[1] = rhs;
        current[2] = comparator;
        current[3] = null;
        try {
            return appendValue(lhs, rhs, comparator);
        } finally {
            current[0] = previousLeft;
            current[1] = previousRight;
            current[2] = previousComparator;
            current[3] = previousDelegation;
            CYCLE_GUARD.exit(path, level, lhs, rhs);
        }
    }

    /**
     * Appends to the {@code builder} the {@code compareTo(Object)} result of the superclass.
     *
     * @param superCompareTo result of calling {@code super.compareTo(Object)}.
     * @return {@code this} instance.
     * @since 2.0
     */
    public CompareToBuilder appendSuper(final int superCompareTo) {
        return isDecided() ? this : setComparison(superCompareTo);
    }

    /**
     * Compares two values already on the comparison path.
     *
     * @param lhs the non-null left-hand object.
     * @param rhs the non-null right-hand object.
     * @param comparator the comparator, or null for natural ordering.
     * @return this builder.
     */
    private CompareToBuilder appendValue(final Object lhs, final Object rhs, final Comparator<?> comparator) {
        if (ObjectUtils.isArray(lhs)) {
            appendArray(lhs, rhs, comparator);
        } else if (comparator == null) {
            @SuppressWarnings("unchecked") // assume this can be done; if not throw CCE as per Javadoc
            final Comparable<Object> comparable = (Comparable<Object>) lhs;
            comparison = comparable.compareTo(rhs);
        } else {
            @SuppressWarnings("unchecked") // assume this can be done; if not throw CCE as per Javadoc
            final Comparator<Object> comparator2 = (Comparator<Object>) comparator;
            comparison = comparator2.compare(lhs, rhs);
        }
        return this;
    }

    /**
     * Returns a negative Integer, a positive Integer, or zero as the {@code builder} has judged the "left-hand" side as less than, greater than, or equal to
     * the "right-hand" side.
     *
     * @return final comparison result as an Integer.
     * @see #toComparison()
     * @since 3.0
     */
    @Override
    public Integer build() {
        return Integer.valueOf(toComparison());
    }

    /**
     * Checks the array references and lengths, recording the result if they determine the comparison.
     *
     * @param lhs the left-hand array.
     * @param rhs the right-hand array.
     * @return the common array length, or zero if no elements need to be compared.
     */
    private int checkArrays(final Object lhs, final Object rhs) {
        if (!checkReferences(lhs, rhs)) {
            return 0;
        }
        final int lhsLength = Array.getLength(lhs);
        final int rhsLength = Array.getLength(rhs);
        if (lhsLength != rhsLength) {
            comparison = Integer.compare(lhsLength, rhsLength);
            return 0;
        }
        return lhsLength;
    }

    /**
     * Checks the current result and the references, recording their order if exactly one reference is {@code null}.
     *
     * @param lhs the left-hand object.
     * @param rhs the right-hand object.
     * @return whether the objects are distinct, non-null, and still need to be compared.
     */
    private boolean checkReferences(final Object lhs, final Object rhs) {
        if (isDecided() || lhs == rhs) {
            return false;
        }
        if (lhs == null) {
            comparison = -1;
            return false;
        }
        if (rhs == null) {
            comparison = 1;
            return false;
        }
        return true;
    }

    /**
     * Tests whether a previous comparison has determined the order.
     *
     * @return whether the comparison is nonzero.
     */
    private boolean isDecided() {
        return comparison != 0;
    }

    /**
     * Sets the result of the next comparison.
     *
     * @param result the comparison result.
     * @return {@code this} instance.
     */
    private CompareToBuilder setComparison(final int result) {
        comparison = result;
        return this;
    }

    /**
     * Returns a negative integer, a positive integer, or zero as the {@code builder} has judged the "left-hand" side as less than, greater than, or equal to
     * the "right-hand" side.
     *
     * @return final comparison result.
     * @see #build()
     */
    public int toComparison() {
        return comparison;
    }
}

