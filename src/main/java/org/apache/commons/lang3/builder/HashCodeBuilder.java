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

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.Collection;
import java.util.Comparator;
import java.util.Objects;

import org.apache.commons.lang3.ArraySorter;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.ObjectUtils;
import org.apache.commons.lang3.Validate;

/**
 * Assists in implementing {@link Object#hashCode()} methods.
 *
 * <p>
 * This class enables a good {@code hashCode} method to be built for any class. It follows the rules laid out in
 * the book <a href="https://www.oracle.com/technetwork/java/effectivejava-136174.html">Effective Java</a> by Joshua Bloch. Writing a
 * good {@code hashCode} method is actually quite difficult. This class aims to simplify the process.
 * </p>
 *
 * <p>
 * The following is the approach taken. When appending a data field, the current total is multiplied by the
 * multiplier then a relevant value
 * for that data type is added. For example, if the current hashCode is 17, and the multiplier is 37, then
 * appending the integer 45 will create a hash code of 674, namely 17 * 37 + 45.
 * </p>
 *
 * <p>
 * All relevant fields from the object should be included in the {@code hashCode} method. Derived fields may be
 * excluded. In general, any field used in the {@code equals} method must be used in the {@code hashCode}
 * method.
 * </p>
 *
 * <p>
 * To use this class write code as follows:
 * </p>
 *
 * <pre>
 * public class Person {
 *   String name;
 *   int age;
 *   boolean smoker;
 *   ...
 *
 *   public int hashCode() {
 *     // you pick a hard-coded, randomly chosen, non-zero, odd number
 *     // ideally different for each class
 *     return new HashCodeBuilder(17, 37).
 *       append(name).
 *       append(age).
 *       append(smoker).
 *       toHashCode();
 *   }
 * }
 * </pre>
 *
 * <p>
 * If required, the superclass {@code hashCode()} can be added using {@link #appendSuper}.
 * </p>
 *
 * <p>
 * Alternatively, the {@code reflectionHashCode} methods use reflection to determine which fields to include. By default, they call
 * {@code setAccessible(true)} to access private fields. If the {@code "AbstractReflection.forceAccessible"} system property is {@code false},
 * they read only public fields accessible under normal Java access checks, just like {@link EqualsBuilder#reflectionEquals(Object, Object, String...)}.
 * </p>
 *
 * <p>
 * See also {@link AbstractBuilder#setForceAccessible(boolean)} for details on how the system property is read and interpreted.
 * </p>
 *
 * <p>
 * For a {@link String} argument, the {@code reflectionHashCode} methods compute {@code initialValue * multiplier + string.hashCode()}.
 * This avoids reflecting on the string's lazy hash code cache. Field exclusions and accessibility settings do not affect this calculation.
 * </p>
 *
 * <p>
 * A typical invocation for this method would look like:
 * </p>
 *
 * <pre>
 * public int hashCode() {
 *   return HashCodeBuilder.reflectionHashCode(this);
 * }
 * </pre>
 *
 * <p>
 * The {@link HashCodeExclude} annotation can be used to exclude fields from being
 * used by the {@code reflectionHashCode} methods.
 * </p>
 *
 * @see AbstractBuilder#setForceAccessible(boolean)
 * @since 1.0
 */
public class HashCodeBuilder extends AbstractReflection implements Builder<Integer> {

    /**
     * Builds instances of {@link HashCodeBuilder}.
     *
     * <p>
     * Defaults to an initial value of {@value HashCodeBuilder#DEFAULT_INITIAL_VALUE} and a multiplier of {@value HashCodeBuilder#DEFAULT_MULTIPLIER_VALUE}.
     * </p>
     */
    public static class Builder extends AbstractBuilder<Builder> {

        private int initialOddNumber = DEFAULT_INITIAL_VALUE;

        private int multiplierOddNumber = DEFAULT_MULTIPLIER_VALUE;

        /**
         * Constructs a new Builder instance.
         */
        private Builder() {
            // empty
        }

        /**
         * Gets a new {@link HashCodeBuilder} with the current settings.
         *
         * @return a new instance.
         * @throws IllegalArgumentException if the initial value or multiplier is even.
         */
        @Override
        public HashCodeBuilder get() {
            return new HashCodeBuilder(this);
        }

        /**
         * Sets an odd number used as the initial value.
         *
         * @param initialOddNumber An odd number used as the initial value.
         * @return {@code this} instance.
         */
        public Builder setInitialOddNumber(final int initialOddNumber) {
            this.initialOddNumber = initialOddNumber;
            return asThis();
        }

        /**
         * Sets an odd number used as the multiplier.
         *
         * @param multiplierOddNumber An odd number used as the multiplier.
         * @return {@code this} instance.
         */
        public Builder setMultiplierOddNumber(final int multiplierOddNumber) {
            this.multiplierOddNumber = multiplierOddNumber;
            return asThis();
        }

    }

    /**
     * The default initial hash code.
     */
    private static final int DEFAULT_INITIAL_VALUE = 17;

    /**
     * The default hash code multiplier.
     */
    private static final int DEFAULT_MULTIPLIER_VALUE = 37;

    /**
     * Detects cycles among the objects on the current reflection path in this thread, so that
     * {@link #reflectionAppend(Object, Class, HashCodeBuilder, boolean, String[])} visits each object at most once per path, and
     * {@link #append(Object)} does not recurse into an object being reflected on.
     */
    private static final CycleGuard.ForObjects REFLECTION_GUARD = CycleGuard.ofObjects();

    /**
     * Detects cycles among the objects on the current {@link #append(Object)} path in this thread, so that an object already on the path is cut at its first
     * repetition. This is kept separate from {@link #REFLECTION_GUARD} so that guarding {@code append} against its own re-entrant cycles does not trip the
     * reflection cycle guard checked by {@link #reflectionAppend(Object, Class, HashCodeBuilder, boolean, String[])}.
     */
    private static final CycleGuard.ForObjects APPEND_GUARD = CycleGuard.ofObjects();

    /**
     * Gets the cycle guard of {@link #append(Object)}, for tests.
     *
     * @return the cycle guard of {@link #append(Object)}.
     */
    static CycleGuard.ForObjects getAppendGuard() {
        return APPEND_GUARD;
    }

    /**
     * Constructs a new {@link Builder} with the same defaults as {@link #HashCodeBuilder()}.
     *
     * @return A new Builder.
     */
    public static Builder builder() {
        return new Builder();
    }

    /**
     * Tests whether the registry contains the given object. Used by the reflection methods to avoid
     * infinite loops.
     *
     * @param value
     *            The object to lookup in the registry.
     * @return boolean {@code true} if the registry contains the given object.
     */
    static boolean isRegistered(final Object value) {
        return REFLECTION_GUARD.contains(value);
    }

    /**
     * Gets the cycle guard of the reflection methods, for tests.
     *
     * @return the cycle guard of the reflection methods.
     */
    static CycleGuard.ForObjects getReflectionGuard() {
        return REFLECTION_GUARD;
    }

    /**
     * Appends the fields and values defined by the given object of the given {@link Class}.
     *
     * @param object
     *            the object to append details of
     * @param clazz
     *            the class to append details of
     * @param builder
     *            the builder to append to
     * @param useTransients
     *            whether to use transient fields
     * @param excludeFields
     *            Collection of String field names to exclude from use in calculation of hash code
     */
    private static void reflectionAppend(final Object object, final Class<?> clazz, final HashCodeBuilder builder, final boolean useTransients,
            final String[] excludeFields) {
        final Object[] path = REFLECTION_GUARD.path();
        final int level = REFLECTION_GUARD.enter(path, object);
        if (level == CycleGuard.CYCLE) {
            return;
        }
        try {
            // The elements in the returned array are not sorted and are not in any particular order.
            final Field[] fields = ArraySorter.sort(clazz.getDeclaredFields(), Comparator.comparing(Field::getName));
            final Reflection values = new Reflection();
            for (final Field field : fields) {
                if (!ArrayUtils.contains(excludeFields, field.getName())
                    && !field.getName().contains("$")
                    && (useTransients || !Modifier.isTransient(field.getModifiers()))
                    && !Modifier.isStatic(field.getModifiers())
                    && !field.isAnnotationPresent(HashCodeExclude.class)) {
                    if (values.read(builder, field, object, null)) {
                        builder.append(values.left);
                    }
                }
            }
        } finally {
            REFLECTION_GUARD.exit(path, level, object);
        }
    }

    /**
     * Uses reflection to build a valid hash code from the fields of {@code object}.
     *
     * <p>
     * For a {@link String}, this method appends {@link String#hashCode()} once without inspecting any fields.
     * </p>
     *
     * <p>
     * By default, this method calls {@code setAccessible(true)} to access private fields, which can throw a {@link SecurityException} if access is denied.
     * Set the {@code "AbstractReflection.forceAccessible"} system property to {@code false} to hash only public fields readable without forcing access.
     * </p>
     *
     * <p>
     * Transient members will be not be used, as they are likely derived fields, and not part of the value of the
     * {@link Object}.
     * </p>
     *
     * <p>
     * Static fields will not be tested. Superclass fields will be included.
     * </p>
     *
     * <p>
     * Two randomly chosen, non-zero, odd numbers must be passed in. Ideally these should be different for each class,
     * however this is not vital. Prime numbers are preferred, especially for the multiplier.
     * </p>
     *
     * @param initialNonZeroOddNumber
     *            a non-zero, odd number used as the initial value. This will be the returned
     *            value if no fields are found to include in the hash code
     * @param multiplierNonZeroOddNumber
     *            a non-zero, odd number used as the multiplier
     * @param object
     *            the Object to create a {@code hashCode} for
     * @return int hash code
     * @throws NullPointerException Thrown if the Object is {@code null}.
     * @throws IllegalArgumentException Thrown if the number is zero or even.
     * @see HashCodeExclude
     */
    public static int reflectionHashCode(final int initialNonZeroOddNumber, final int multiplierNonZeroOddNumber, final Object object) {
        return reflectionHashCode(initialNonZeroOddNumber, multiplierNonZeroOddNumber, object, false, null);
    }

    /**
     * Uses reflection to build a valid hash code from the fields of {@code object}.
     *
     * <p>
     * For a {@link String}, this method appends {@link String#hashCode()} once without inspecting any fields.
     * </p>
     *
     * <p>
     * By default, this method calls {@code setAccessible(true)} to access private fields, which can throw a {@link SecurityException} if access is denied.
     * Set the {@code "AbstractReflection.forceAccessible"} system property to {@code false} to hash only public fields readable without forcing access.
     * </p>
     *
     * <p>
     * If the TestTransients parameter is set to {@code true}, transient members will be tested, otherwise they
     * are ignored, as they are likely derived fields, and not part of the value of the {@link Object}.
     * </p>
     *
     * <p>
     * Static fields will not be tested. Superclass fields will be included.
     * </p>
     *
     * <p>
     * Two randomly chosen, non-zero, odd numbers must be passed in. Ideally these should be different for each class,
     * however this is not vital. Prime numbers are preferred, especially for the multiplier.
     * </p>
     *
     * @param initialNonZeroOddNumber
     *            a non-zero, odd number used as the initial value. This will be the returned
     *            value if no fields are found to include in the hash code
     * @param multiplierNonZeroOddNumber
     *            a non-zero, odd number used as the multiplier
     * @param object
     *            the Object to create a {@code hashCode} for
     * @param testTransients
     *            whether to include transient fields
     * @return int hash code
     * @throws NullPointerException Thrown if the Object is {@code null}.
     * @throws IllegalArgumentException Thrown if the number is zero or even.
     * @see HashCodeExclude
     */
    public static int reflectionHashCode(final int initialNonZeroOddNumber, final int multiplierNonZeroOddNumber, final Object object,
            final boolean testTransients) {
        return reflectionHashCode(initialNonZeroOddNumber, multiplierNonZeroOddNumber, object, testTransients, null);
    }

    /**
     * Uses reflection to build a valid hash code from the fields of {@code object}.
     *
     * <p>
     * For a {@link String}, this method appends {@link String#hashCode()} once without inspecting any fields.
     * </p>
     *
     * <p>
     * By default, this method calls {@code setAccessible(true)} to access private fields, which can throw a {@link SecurityException} if access is denied.
     * Set the {@code "AbstractReflection.forceAccessible"} system property to {@code false} to hash only public fields readable without forcing access.
     * </p>
     *
     * <p>
     * If the TestTransients parameter is set to {@code true}, transient members will be tested, otherwise they
     * are ignored, as they are likely derived fields, and not part of the value of the {@link Object}.
     * </p>
     *
     * <p>
     * Static fields will not be included. Superclass fields will be included up to and including the specified
     * superclass. A null superclass is treated as java.lang.Object.
     * </p>
     *
     * <p>
     * Two randomly chosen, non-zero, odd numbers must be passed in. Ideally these should be different for each class,
     * however this is not vital. Prime numbers are preferred, especially for the multiplier.
     * </p>
     *
     * @param <T>
     *            the type of the object involved
     * @param initialNonZeroOddNumber
     *            a non-zero, odd number used as the initial value. This will be the returned
     *            value if no fields are found to include in the hash code
     * @param multiplierNonZeroOddNumber
     *            a non-zero, odd number used as the multiplier
     * @param object
     *            the Object to create a {@code hashCode} for
     * @param testTransients
     *            whether to include transient fields
     * @param reflectUpToClass
     *            the superclass to reflect up to (inclusive), may be {@code null}
     * @param excludeFields
     *            array of field names to exclude from use in calculation of hash code
     * @return int hash code
     * @throws NullPointerException Thrown if the Object is {@code null}.
     * @throws IllegalArgumentException Thrown if the number is zero or even.
     * @see HashCodeExclude
     * @since 2.0
     */
    public static <T> int reflectionHashCode(final int initialNonZeroOddNumber, final int multiplierNonZeroOddNumber, final T object,
            final boolean testTransients, final Class<? super T> reflectUpToClass, final String... excludeFields) {
        Objects.requireNonNull(object, "object");
        final HashCodeBuilder builder = new HashCodeBuilder(initialNonZeroOddNumber, multiplierNonZeroOddNumber);
        if (object instanceof String) {
            return builder.append(object.hashCode()).toHashCode();
        }
        Class<?> clazz = object.getClass();
        reflectionAppend(object, clazz, builder, testTransients, excludeFields);
        while (clazz.getSuperclass() != null && clazz != reflectUpToClass) {
            clazz = clazz.getSuperclass();
            reflectionAppend(object, clazz, builder, testTransients, excludeFields);
        }
        return builder.toHashCode();
    }

    /**
     * Uses reflection to build a valid hash code from the fields of {@code object}.
     *
     * <p>
     * This constructor uses two hard coded choices for the constants needed to build a hash code.
     * </p>
     *
     * <p>
     * For a {@link String}, this method appends {@link String#hashCode()} once without inspecting any fields.
     * </p>
     *
     * <p>
     * By default, this method calls {@code setAccessible(true)} to access private fields, which can throw a {@link SecurityException} if access is denied.
     * Set the {@code "AbstractReflection.forceAccessible"} system property to {@code false} to hash only public fields readable without forcing access.
     * </p>
     *
     * <p>
     * If the TestTransients parameter is set to {@code true}, transient members will be tested, otherwise they
     * are ignored, as they are likely derived fields, and not part of the value of the {@link Object}.
     * </p>
     *
     * <p>
     * Static fields will not be tested. Superclass fields will be included. If no fields are found to include
     * in the hash code, the result of this method will be constant.
     * </p>
     *
     * @param object
     *            the Object to create a {@code hashCode} for
     * @param testTransients
     *            whether to include transient fields
     * @return int hash code
     * @throws NullPointerException Thrown if the object is {@code null}.
     * @see HashCodeExclude
     */
    public static int reflectionHashCode(final Object object, final boolean testTransients) {
        return reflectionHashCode(DEFAULT_INITIAL_VALUE, DEFAULT_MULTIPLIER_VALUE, object,
                testTransients, null);
    }

    /**
     * Uses reflection to build a valid hash code from the fields of {@code object}.
     *
     * <p>
     * This constructor uses two hard coded choices for the constants needed to build a hash code.
     * </p>
     *
     * <p>
     * For a {@link String}, this method appends {@link String#hashCode()} once without inspecting any fields.
     * </p>
     *
     * <p>
     * By default, this method calls {@code setAccessible(true)} to access private fields, which can throw a {@link SecurityException} if access is denied.
     * Set the {@code "AbstractReflection.forceAccessible"} system property to {@code false} to hash only public fields readable without forcing access.
     * </p>
     *
     * <p>
     * Transient members will be not be used, as they are likely derived fields, and not part of the value of the
     * {@link Object}.
     * </p>
     *
     * <p>
     * Static fields will not be tested. Superclass fields will be included. If no fields are found to include
     * in the hash code, the result of this method will be constant.
     * </p>
     *
     * @param object
     *            the Object to create a {@code hashCode} for
     * @param excludeFields
     *            Collection of String field names to exclude from use in calculation of hash code
     * @return int hash code
     * @throws NullPointerException Thrown if the object is {@code null}.
     * @see HashCodeExclude
     */
    public static int reflectionHashCode(final Object object, final Collection<String> excludeFields) {
        return reflectionHashCode(object, ReflectionToStringBuilder.toNoNullStringArray(excludeFields));
    }

    /**
     * Uses reflection to build a valid hash code from the fields of {@code object}.
     *
     * <p>
     * This constructor uses two hard coded choices for the constants needed to build a hash code.
     * </p>
     *
     * <p>
     * For a {@link String}, this method appends {@link String#hashCode()} once without inspecting any fields.
     * </p>
     *
     * <p>
     * By default, this method calls {@code setAccessible(true)} to access private fields, which can throw a {@link SecurityException} if access is denied.
     * Set the {@code "AbstractReflection.forceAccessible"} system property to {@code false} to hash only public fields readable without forcing access.
     * </p>
     *
     * <p>
     * Transient members will be not be used, as they are likely derived fields, and not part of the value of the
     * {@link Object}.
     * </p>
     *
     * <p>
     * Static fields will not be tested. Superclass fields will be included. If no fields are found to include
     * in the hash code, the result of this method will be constant.
     * </p>
     *
     * @param object
     *            the Object to create a {@code hashCode} for
     * @param excludeFields
     *            array of field names to exclude from use in calculation of hash code
     * @return int hash code
     * @throws NullPointerException Thrown if the object is {@code null}.
     * @see HashCodeExclude
     */
    public static int reflectionHashCode(final Object object, final String... excludeFields) {
        return reflectionHashCode(DEFAULT_INITIAL_VALUE, DEFAULT_MULTIPLIER_VALUE, object, false,
                null, excludeFields);
    }

    /**
     * Constant to use in building the hashCode.
     */
    private final int constant;

    /**
     * Running total of the hashCode.
     */
    private int total;

    /**
     * Constructs an instance with an initial value of {@value #DEFAULT_INITIAL_VALUE} and a multiplier of {@value #DEFAULT_MULTIPLIER_VALUE}.
     */
    public HashCodeBuilder() {
        this(builder());
    }

    private HashCodeBuilder(final Builder builder) {
        super(builder);
        Validate.isTrue(builder.initialOddNumber % 2 != 0, "HashCodeBuilder requires an odd initial value");
        Validate.isTrue(builder.multiplierOddNumber % 2 != 0, "HashCodeBuilder requires an odd multiplier");
        constant = builder.multiplierOddNumber;
        total = builder.initialOddNumber;
    }

    /**
     * Two randomly chosen, odd numbers must be passed in. Ideally these should be different for each class,
     * however this is not vital.
     *
     * <p>
     * Prime numbers are preferred, especially for the multiplier.
     * </p>
     *
     * @param initialOddNumber
     *            an odd number used as the initial value
     * @param multiplierOddNumber
     *            an odd number used as the multiplier
     * @throws IllegalArgumentException Thrown if the number is even.
     */
    public HashCodeBuilder(final int initialOddNumber, final int multiplierOddNumber) {
        this(builder().setInitialOddNumber(initialOddNumber).setMultiplierOddNumber(multiplierOddNumber));
    }

    /**
     * Appends a {@code hashCode} for a {@code boolean}.
     *
     * <p>
     * This adds {@code 0} when true, and {@code 1} when false to the {@code hashCode}.
     * </p>
     * <p>
     * This is in contrast to the standard {@link Boolean#hashCode()} handling, which computes
     * a {@code hashCode} value of {@code 1231} for {@link Boolean} instances
     * that represent {@code true} or {@code 1237} for {@link Boolean} instances
     * that represent {@code false}.
     * </p>
     * <p>
     * This is in accordance with the <em>Effective Java</em> design.
     * </p>
     *
     * @param value
     *            the boolean to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final boolean value) {
        total = total * constant + (value ? 0 : 1);
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code boolean} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final boolean[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final boolean element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code byte}.
     *
     * @param value
     *            the byte to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final byte value) {
        total = total * constant + value;
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code byte} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final byte[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final byte element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code char}.
     *
     * @param value
     *            the char to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final char value) {
        total = total * constant + value;
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code char} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final char[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final char element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code double}.
     *
     * @param value
     *            the double to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final double value) {
        return append(Double.doubleToLongBits(value));
    }

    /**
     * Appends a {@code hashCode} for a {@code double} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final double[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final double element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code float}.
     *
     * @param value
     *            the float to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final float value) {
        total = total * constant + Float.floatToIntBits(value);
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code float} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final float[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final float element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for an {@code int}.
     *
     * @param value
     *            the int to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final int value) {
        total = total * constant + value;
        return this;
    }

    /**
     * Appends a {@code hashCode} for an {@code int} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final int[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final int element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code long}.
     *
     * @param value
     *            the long to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    // NOTE: This method uses >> and not >>> as Effective Java and
    //       Long.hashCode do. Ideally we should switch to >>> at
    //       some stage. There are backwards compat issues, so
    //       that will have to wait for the time being. See LANG-342.
    public HashCodeBuilder append(final long value) {
        total = total * constant + (int) (value ^ value >> 32);
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code long} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final long[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final long element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for an {@link Object}.
     *
     * @param object
     *            the Object to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final Object object) {
        if (object == null || isRegistered(object)) {
            total = total * constant;
            return this;
        }
        final Object[] path = APPEND_GUARD.path();
        final int level = APPEND_GUARD.enter(path, object);
        if (level == CycleGuard.CYCLE) {
            // Already on the current append path: a cycle.
            total = total * constant;
            return this;
        }
        try {
            appendNonNull(object);
        } finally {
            APPEND_GUARD.exit(path, level, object);
        }
        return this;
    }

    /**
     * Appends the {@code hashCode} of a non-null {@link Object} or array without cycle checks.
     *
     * @param object the non-null Object to add to the {@code hashCode}.
     */
    private void appendNonNull(final Object object) {
        if (ObjectUtils.isArray(object)) {
            appendArray(object);
        } else {
            total = total * constant + object.hashCode();
        }
    }

    /**
     * Appends a {@code hashCode} for an {@link Object} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final Object[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final Object element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code short}.
     *
     * @param value
     *            the short to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final short value) {
        total = total * constant + value;
        return this;
    }

    /**
     * Appends a {@code hashCode} for a {@code short} array.
     *
     * @param array
     *            the array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public HashCodeBuilder append(final short[] array) {
        if (array == null) {
            total = total * constant;
        } else {
            for (final short element : array) {
                append(element);
            }
        }
        return this;
    }

    /**
     * Appends a {@code hashCode} for an array.
     *
     * @param object
     *            the array to add to the {@code hashCode}
     */
    private void appendArray(final Object object) {
        // 'Switch' on type of array, to dispatch to the correct handler
        // This handles multidimensional arrays
        if (object instanceof long[]) {
            append((long[]) object);
        } else if (object instanceof int[]) {
            append((int[]) object);
        } else if (object instanceof short[]) {
            append((short[]) object);
        } else if (object instanceof char[]) {
            append((char[]) object);
        } else if (object instanceof byte[]) {
            append((byte[]) object);
        } else if (object instanceof double[]) {
            append((double[]) object);
        } else if (object instanceof float[]) {
            append((float[]) object);
        } else if (object instanceof boolean[]) {
            append((boolean[]) object);
        } else {
            // Not an array of primitives
            append((Object[]) object);
        }
    }

    /**
     * Adds the result of super.hashCode() to this builder.
     *
     * @param superHashCode
     *            the result of calling {@code super.hashCode()}
     * @return {@code this} instance.
     * @since 2.0
     */
    public HashCodeBuilder appendSuper(final int superHashCode) {
        total = total * constant + superHashCode;
        return this;
    }

    /**
     * Returns the computed {@code hashCode}.
     *
     * @return {@code hashCode} based on the fields appended
     * @since 3.0
     */
    @Override
    public Integer build() {
        return Integer.valueOf(toHashCode());
    }

    /**
     * Implements equals using the hash code.
     *
     * @since 3.13.0
     */
    @Override
    public boolean equals(final Object obj) {
        if (this == obj) {
            return true;
        }
        if (!(obj instanceof HashCodeBuilder)) {
            return false;
        }
        final HashCodeBuilder other = (HashCodeBuilder) obj;
        return total == other.total;
    }

    /**
     * Returns the computed {@code hashCode} from {@link #toHashCode()} due to the likelihood of bugs in mis-calling {@link #toHashCode()} and the unlikeliness
     * of it mattering what the hashCode for {@link HashCodeBuilder} itself is.
     *
     * @return {@code hashCode} based on the fields appended
     * @since 2.5
     */
    @Override
    public int hashCode() {
        return toHashCode();
    }

    /**
     * Returns the computed {@code hashCode}.
     *
     * @return {@code hashCode} based on the fields appended
     */
    public int toHashCode() {
        return total;
    }

}
