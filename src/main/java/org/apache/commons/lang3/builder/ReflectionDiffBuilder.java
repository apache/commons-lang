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
import java.util.Arrays;
import java.util.Objects;

import org.apache.commons.lang3.ArraySorter;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.ClassUtils;
import org.apache.commons.lang3.reflect.FieldUtils;

/**
 * Assists in implementing {@link Diffable#diff(Object)} methods.
 *
 * <p>
 * All non-static, non-transient fields (including inherited fields) of the objects to diff are discovered using reflection and compared for differences.
 * </p>
 *
 * <p>
 * See {@link AbstractBuilder#setForceAccessible(boolean)} to learn how to override the {@code "AbstractReflection.forceAccessible"} system property
 * when comparing inaccessible fields.
 * </p>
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
 *   ...
 *
 *   public DiffResult<Person> diff(Person obj) {
 *     // No need for null check, as NullPointerException correct if obj is null
 *     return ReflectionDiffBuilder.<Person>builder()
 *       .setDiffBuilder(DiffBuilder.<Person>builder()
 *           .setLeft(this)
 *           .setRight(obj)
 *           .setStyle(ToStringStyle.SHORT_PREFIX_STYLE)
 *           .build())
 *       .setExcludeFieldNames("userName", "password")
 *       .build()  // -> ReflectionDiffBuilder
 *       .build(); // -> DiffResult
 *   }
 * }
 * }</pre>
 *
 * <p>
 * The configured {@link ToStringStyle} is embedded in the returned {@link DiffResult} and influences the style of the
 * {@code DiffResult.toString()} method. This style choice can be overridden by calling {@link DiffResult#toString(ToStringStyle)}.
 * </p>
 * <p>
 * See {@link DiffBuilder} for a non-reflection based version of this class.
 * </p>
 *
 * @param <T> type of the left and right object to diff.
 * @see Diffable
 * @see Diff
 * @see DiffResult
 * @see ToStringStyle
 * @see DiffBuilder
 * @see AbstractBuilder#setForceAccessible(boolean)
 * @since 3.6
 */
public class ReflectionDiffBuilder<T> extends AbstractReflection implements Builder<DiffResult<T>> {

    /**
     * Constructs a new instance.
     *
     * @param <T> type of the left and right object.
     * @since 3.15.0
     */
    public static final class Builder<T> extends AbstractBuilder<Builder<T>> {

        private String[] excludeFieldNames = ArrayUtils.EMPTY_STRING_ARRAY;
        private DiffBuilder<T> diffBuilder;

        /**
         * Constructs a new instance.
         */
        public Builder() {
            // empty
        }

        /**
         * Builds a new configured {@link ReflectionDiffBuilder}.
         *
         * @return A new configured {@link ReflectionDiffBuilder}.
         */
        public ReflectionDiffBuilder<T> build() {
            return new ReflectionDiffBuilder<>(this);
        }

        @Override
        public ReflectionDiffBuilder<T> get() {
            return build();
        }

        /**
         * Sets the DiffBuilder.
         *
         * @param diffBuilder The DiffBuilder.
         * @return {@code this} instance.
         */
        public Builder<T> setDiffBuilder(final DiffBuilder<T> diffBuilder) {
            this.diffBuilder = diffBuilder;
            return this;
        }

        /**
         * Sets field names to exclude from output. Intended for fields like {@code "password"} or {@code "lastModificationDate"}.
         *
         * @param excludeFieldNames field names to exclude.
         * @return {@code this} instance.
         */
        public Builder<T> setExcludeFieldNames(final String... excludeFieldNames) {
            this.excludeFieldNames = toExcludeFieldNames(excludeFieldNames);
            return this;
        }

    }

    /**
     * Detects cycles among the object pairs on the current {@link #build()} and {@link DiffBuilder} path in this thread, so that a pair already on the path, in
     * either order, is cut at its first repetition.
     */
    private static final CycleGuard.ForPairs CYCLE_GUARD = CycleGuard.ofPairs();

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
     * Gets the cycle guard of this class, for tests and {@link DiffBuilder}.
     *
     * @return the cycle guard of this class.
     */
    static CycleGuard.ForPairs getCycleGuard() {
        return CYCLE_GUARD;
    }

    private static String[] toExcludeFieldNames(final String[] excludeFieldNames) {
        if (excludeFieldNames == null) {
            return ArrayUtils.EMPTY_STRING_ARRAY;
        }
        // clone and remove nulls
        return ArraySorter.sort(ReflectionToStringBuilder.toNoNullStringArray(excludeFieldNames));
    }

    private final DiffBuilder<T> diffBuilder;

    /**
     * Field names to exclude from output. Intended for fields like {@code "password"} or {@code "lastModificationDate"}.
     */
    private String[] excludeFieldNames;

    /**
     * Constructs a new instance.
     *
     * @param builder A non-null Builder.
     * @throws NullPointerException Thrown on null input.
     */
    private ReflectionDiffBuilder(final Builder<T> builder) {
        super(Objects.requireNonNull(builder, "builder"));
        this.diffBuilder = Objects.requireNonNull(builder.diffBuilder, "diffBuilder");
        this.excludeFieldNames = Objects.requireNonNull(builder.excludeFieldNames, "excludeFieldNames");
    }

    /**
     * Constructs a new instance.
     *
     * @param diffBuilder A non-null DiffBuilder.
     * @param excludeFieldNames A non-null String array.
     * @throws NullPointerException Thrown on null input.
     */
    private ReflectionDiffBuilder(final DiffBuilder<T> diffBuilder, final String[] excludeFieldNames) {
        this(ReflectionDiffBuilder.<T>builder().setDiffBuilder(diffBuilder).setExcludeFieldNames(excludeFieldNames));
    }

    /**
     * Constructs a builder for the specified objects with the specified style.
     *
     * <p>
     * If {@code left == right} or {@code left.equals(right)} then the builder will not evaluate any calls to {@code append(...)} and will return an empty
     * {@link DiffResult} when {@link #build()} is executed.
     * </p>
     *
     * @param left  {@code this} object.
     * @param right The object to diff against.
     * @param style The style will use when outputting the objects, {@code null} uses the default
     * @throws IllegalArgumentException Thrown if {@code left} or {@code right} is {@code null}.
     * @deprecated Use {@link Builder}.
     */
    @Deprecated
    public ReflectionDiffBuilder(final T left, final T right, final ToStringStyle style) {
        this(DiffBuilder.<T>builder().setLeft(left).setRight(right).setStyle(style).build(), ArrayUtils.EMPTY_STRING_ARRAY);
    }

    private boolean accept(final Field field) {
        if (field.getName().indexOf(ClassUtils.INNER_CLASS_SEPARATOR_CHAR) != -1 || Modifier.isTransient(field.getModifiers())
                || Modifier.isStatic(field.getModifiers()) || Arrays.binarySearch(excludeFieldNames, field.getName()) >= 0) {
            // Rejected.
            return false;
        }
        return !field.isAnnotationPresent(DiffExclude.class);
    }

    /**
     * Appends fields using reflection.
     *
     * @param clazz the class whose fields to compare.
     */
    private void appendFields(final Class<?> clazz) {
        for (final Field field : FieldUtils.getAllFields(clazz)) {
            if (accept(field) && trySetAccessible(field)) {
                diffBuilder.append(field.getName(), Reflection.getUnchecked(field, getLeft()), Reflection.getUnchecked(field, getRight()));
            }
        }
    }

    /**
     * {@inheritDoc}
     *
     * <p>
     * Skips reflection if the objects are identical or the supplied {@link DiffBuilder} has already determined that they are equal.
     * </p>
     *
     * <p>
     * Fields that cannot be made accessible are skipped. Exceptions thrown while reading or comparing accessible fields propagate to the caller.
     * If the comparison fails, the supplied {@link DiffBuilder} retains only the differences it held before this call.
     * </p>
     *
     * @throws SecurityException Thrown if access to the list of declared fields is denied.
     * @throws IllegalArgumentException Thrown if a field of the left object cannot be read from the right object.
     */
    @Override
    public DiffResult<T> build() {
        final T left = getLeft();
        final T right = getRight();
        if (left == right || diffBuilder.isTriviallyEqual()) {
            return diffBuilder.build();
        }
        final int initialSize = diffBuilder.getNumberOfDiffs();
        final Object[] path = CYCLE_GUARD.path();
        final int level = CYCLE_GUARD.enter(path, left, right);
        if (level == CycleGuard.CYCLE) {
            return diffBuilder.build();
        }
        boolean completed = false;
        try {
            appendFields(left.getClass());
            final DiffResult<T> result = diffBuilder.build();
            completed = true;
            return result;
        } finally {
            CYCLE_GUARD.exit(path, level, left, right);
            if (!completed) {
                diffBuilder.removeDiffsFrom(initialSize);
            }
        }
    }

    /**
     * Gets the field names that should be excluded from the diff.
     *
     * @return The excludeFieldNames.
     * @since 3.13.0
     */
    public String[] getExcludeFieldNames() {
        return excludeFieldNames.clone();
    }

    private T getLeft() {
        return diffBuilder.getLeft();
    }

    private T getRight() {
        return diffBuilder.getRight();
    }

    /**
     * Sets the field names to exclude.
     *
     * @param excludeFieldNames The field names to exclude from the diff or {@code null}.
     * @return {@code this} instance.
     * @since 3.13.0
     * @deprecated Use {@link Builder#setExcludeFieldNames(String[])}.
     */
    @Deprecated
    public ReflectionDiffBuilder<T> setExcludeFieldNames(final String... excludeFieldNames) {
        this.excludeFieldNames = toExcludeFieldNames(excludeFieldNames);
        return this;
    }

    /**
     * Tries to make a field accessible using this builder's accessibility setting.
     *
     * @param field the field to access.
     * @return whether the field can be compared.
     */
    private boolean trySetAccessible(final Field field) {
        final boolean forceAccessible = isForceAccessible();
        try {
            return setAccessible(forceAccessible, field);
        } catch (final RuntimeException ex) {
            // Java 8 has no InaccessibleObjectException.
            if (ex instanceof SecurityException || "java.lang.reflect.InaccessibleObjectException".equals(ex.getClass().getName())) {
                return false;
            }
            throw ex;
        }
    }

}
