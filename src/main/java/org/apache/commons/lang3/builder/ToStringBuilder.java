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

import java.util.Objects;
import java.util.function.Supplier;

import org.apache.commons.lang3.ObjectUtils;

/**
 * Assists in implementing {@link Object#toString()} methods.
 *
 * <p>
 * This class enables a good and consistent {@code toString()} to be built for any
 * class or object. This class aims to simplify the process by:
 * </p>
 * <ul>
 *  <li>allowing field names</li>
 *  <li>handling all types consistently</li>
 *  <li>handling nulls consistently</li>
 *  <li>outputting arrays and multi-dimensional arrays</li>
 *  <li>enabling the detail level to be controlled for Objects and Collections</li>
 *  <li>handling class hierarchies</li>
 * </ul>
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
 *
 *   ...
 *
 *   public String toString() {
 *     return new ToStringBuilder(this).
 *       append("name", name).
 *       append("age", age).
 *       append("smoker", smoker).
 *       toString();
 *   }
 * }
 * </pre>
 *
 * <p>
 * This will produce a toString of the format:
 * {@code Person@7f54[name=Stephen,age=29,smoker=false]}
 * </p>
 *
 * <p>
 * To add the superclass {@code toString}, use {@link #appendSuper}.
 * To append the {@code toString} from an object that is delegated
 * to (or any other object), use {@link #appendToString}.
 * </p>
 *
 * <p>
 * Alternatively, {@code reflectionToString} uses reflection to determine which fields to append. By default, it calls {@code setAccessible(true)}
 * to read private fields. With forced access disabled, it reads only public fields accessible under normal Java access checks and treats unreadable
 * fields as null.
 * </p>
 *
 * <p>
 * See also {@link AbstractReflection.AbstractBuilder#setForceAccessible(boolean)} to learn how the {@code "AbstractReflection.forceAccessible"} system property controls
 * whether {@code reflectionToString} calls {@code setAccessible(true)} on fields.
 * </p>
 *
 * <p>
 * A typical invocation for this method would look like:
 * </p>
 *
 * <pre>
 * public String toString() {
 *   return ToStringBuilder.reflectionToString(this);
 * }
 * </pre>
 *
 * <p>
 * You can also use the builder to debug 3rd party objects:
 * </p>
 *
 * <pre>
 * System.out.println("An object: " + ToStringBuilder.reflectionToString(anObject));
 * </pre>
 *
 * <p>
 * The exact format of the {@code toString} is determined by
 * the {@link ToStringStyle} passed into the constructor.
 * </p>
 *
 * @see AbstractReflection.AbstractBuilder#setForceAccessible(boolean)
 * @since 1.0
 */
public class ToStringBuilder extends AbstractReflection implements Builder<String> {

    /**
     * Builds instances of CompareToBuilder.
     *
     * @since 3.21.0
     */
    public static class Builder extends AbstractBuilder<Builder> {

        private Object object;
        private ToStringStyle style;
        private StringBuffer buffer;

        /**
         * Constructs a new Builder instance.
         */
        private Builder() {
            // empty
        }

        @Override
        public ToStringBuilder get() {
            return new ToStringBuilder(this);
        }

        /**
         * Sets the {@link StringBuffer} to populate, may be null.
         *
         * @param buffer The {@link StringBuffer} to populate, may be null
         * @return {@code this} builder instance.
         */
        public Builder setBuffer(final StringBuffer buffer) {
            this.buffer = buffer;
            return asThis();
        }

        /**
         * Sets the Object to build a {@code toString} for, not recommended to be null.
         *
         * @param object The Object to build a {@code toString} for, not recommended to be null.
         * @return {@code this} builder instance.
         */
        public Builder setObject(final Object object) {
            this.object = object;
            return asThis();
        }

        /**
         * Sets the style of the {@code toString} to create, null uses the default style.
         *
         * @param style The style of the {@code toString} to create, null uses the default style
         * @return {@code this} builder instance.
         */
        public Builder setStyle(final ToStringStyle style) {
            this.style = style;
            return asThis();
        }
    }

    /**
     * Builds one part of a larger output, releasing its root and traversal even when another part fails.
     */
    static final class Part extends ToStringBuilder implements AutoCloseable {

        /**
         * Starts a part and tracks its buffer until the caller closes it.
         *
         * @param object the object to format.
         * @param style the style to use, or {@code null} for the default.
         */
        Part(final Object object, final ToStringStyle style) {
            super(builder().setObject(object).setStyle(style), true);
        }

        @Override
        public void close() {
            abortOutput(null);
        }
    }

    /**
     * Tracks cleanup only while a constructor or a diff part can still abandon its output.
     */
    private static final class PendingOutput {

        /**
         * Whether a failed completion already released this output's registration.
         */
        private boolean completionFailed;

        /**
         * Whether a failed operation interrupted a direct style call on this buffer.
         */
        private boolean interruptedDirectOutput;
    }

    /**
     * The default style of output to use, not null.
     */
    private static volatile ToStringStyle defaultStyle = ToStringStyle.DEFAULT_STYLE;

    /**
     * Constructs a new Builder.
     *
     * @return A new Builder.
     * @since 3.21.0
     */
    public static Builder builder() {
        return new Builder();
    }

    /**
     * Gets the default {@link ToStringStyle} to use.
     *
     * <p>
     * This method gets a singleton default value, typically for the whole JVM.
     * Changing this default should generally only be done during application startup.
     * It is recommended to pass a {@link ToStringStyle} to the constructor instead
     * of using this global default.
     * </p>
     *
     * <p>
     * This method can be used from multiple threads.
     * Internally, a {@code volatile} variable is used to provide the guarantee
     * that the latest value set using {@link #setDefaultStyle} is the value returned.
     * It is strongly recommended that the default style is only changed during application startup.
     * </p>
     *
     * <p>
     * One reason for changing the default could be to have a verbose style during
     * development and a compact style in production.
     * </p>
     *
     * @return The default {@link ToStringStyle}, never null
     */
    public static ToStringStyle getDefaultStyle() {
        return defaultStyle;
    }

    /**
     * Uses {@link ReflectionToStringBuilder} to generate a
     * {@code toString} for the specified object.
     *
     * @param object  The Object to be output
     * @return The String result
     * @see ReflectionToStringBuilder#toString(Object)
     */
    public static String reflectionToString(final Object object) {
        return ReflectionToStringBuilder.toString(object);
    }

    /**
     * Uses {@link ReflectionToStringBuilder} to generate a
     * {@code toString} for the specified object.
     *
     * @param object  The Object to be output
     * @param style  The style of the {@code toString} to create, may be {@code null}
     * @return The String result
     * @see ReflectionToStringBuilder#toString(Object,ToStringStyle)
     */
    public static String reflectionToString(final Object object, final ToStringStyle style) {
        return ReflectionToStringBuilder.toString(object, style);
    }

    /**
     * Uses {@link ReflectionToStringBuilder} to generate a
     * {@code toString} for the specified object.
     *
     * @param object  The Object to be output
     * @param style  The style of the {@code toString} to create, may be {@code null}
     * @param outputTransients  whether to include transient fields
     * @return The String result
     * @see ReflectionToStringBuilder#toString(Object,ToStringStyle,boolean)
     */
    public static String reflectionToString(final Object object, final ToStringStyle style, final boolean outputTransients) {
        return ReflectionToStringBuilder.toString(object, style, outputTransients);
    }

    /**
     * Uses {@link ReflectionToStringBuilder} to generate a
     * {@code toString} for the specified object.
     *
     * @param <T> The type of the object
     * @param object  The Object to be output
     * @param style  The style of the {@code toString} to create, may be {@code null}
     * @param outputTransients  whether to include transient fields
     * @param reflectUpToClass  The superclass to reflect up to (inclusive), may be {@code null}
     * @return The String result
     * @see ReflectionToStringBuilder#toString(Object,ToStringStyle,boolean,boolean,Class)
     * @since 2.0
     */
    public static <T> String reflectionToString(
        final T object,
        final ToStringStyle style,
        final boolean outputTransients,
        final Class<? super T> reflectUpToClass) {
        return ReflectionToStringBuilder.toString(object, style, outputTransients, false, reflectUpToClass);
    }

    /**
     * Sets the default {@link ToStringStyle} to use.
     *
     * <p>
     * This method sets a singleton default value, typically for the whole JVM.
     * Changing this default should generally only be done during application startup.
     * It is recommended to pass a {@link ToStringStyle} to the constructor instead
     * of changing this global default.
     * </p>
     *
     * <p>
     * This method is not intended for use from multiple threads.
     * Internally, a {@code volatile} variable is used to provide the guarantee
     * that the latest value set is the value returned from {@link #getDefaultStyle}.
     * </p>
     *
     * @param style  The default {@link ToStringStyle}
     * @throws NullPointerException Thrown if the style is {@code null}.
     */
    public static void setDefaultStyle(final ToStringStyle style) {
        defaultStyle = Objects.requireNonNull(style, "style");
    }

    /**
     * Current toString buffer, not null.
     */
    private final StringBuffer buffer;

    /**
     * The object being output, may be null.
     */
    private final Object object;

    /**
     * Cleanup state during reflection builder configuration or while a diff part is open.
     */
    @ToStringExclude
    private transient PendingOutput pendingOutput;

    /**
     * The registration joined at construction, or {@code null} for a null root or a root tracked by output buffer.
     */
    private final ToStringStyle.RootRegistration registration;

    /**
     * The style of output to use, not null.
     */
    private final ToStringStyle style;

    /**
     * Visited-object tracking for this builder's output buffer.
     */
    private final ToStringStyle.Traversal traversal;

    private ToStringBuilder(final Builder builder) {
        this(builder, false);
    }

    /**
     * Initializes the builder. A part must associate its buffer with the root before starting the style.
     *
     * @param builder the builder settings.
     * @param part whether this is one part of a larger output.
     */
    private ToStringBuilder(final Builder builder, final boolean part) {
        super(builder);
        this.style = builder.style != null ? builder.style : getDefaultStyle();
        this.buffer = builder.buffer != null ? builder.buffer : new StringBuffer(512);
        this.object = builder.object;
        this.traversal = ToStringStyle.getTraversal(buffer);
        this.registration = style.start(this, buffer, object, part);
        if (part) {
            pendingOutput = new PendingOutput();
        }
    }

    /**
     * Constructs a builder for the specified object using the default output style.
     *
     * <p>
     * This default style is obtained from {@link #getDefaultStyle()}.
     * </p>
     *
     * @param object  The Object to build a {@code toString} for, not recommended to be null
     */
    public ToStringBuilder(final Object object) {
        this(object, null, null);
    }

    /**
     * Constructs a builder for the specified object using the defined output style.
     *
     * <p>
     * If the style is {@code null}, the default style is used.
     * </p>
     *
     * @param object  The Object to build a {@code toString} for, not recommended to be null
     * @param style  The style of the {@code toString} to create, null uses the default style
     */
    public ToStringBuilder(final Object object, final ToStringStyle style) {
        this(object, style, null);
    }

    /**
     * Constructs a builder for the specified object.
     *
     * <p>
     * If the style is {@code null}, the default style is used.
     * </p>
     *
     * <p>
     * If the buffer is {@code null}, a new one is created.
     * </p>
     *
     * @param object  The Object to build a {@code toString} for, not recommended to be null
     * @param style  The style of the {@code toString} to create, null uses the default style
     * @param buffer  The {@link StringBuffer} to populate, may be null
     */
    public ToStringBuilder(final Object object, final ToStringStyle style, final StringBuffer buffer) {
        this(builder().setObject(object).setStyle(style).setBuffer(buffer));
    }

    /**
     * Releases an unfinished output and restores any state borrowed from an enclosing output.
     *
     * @param restoreTraversal restores earlier visits, or {@code null} for a new traversal.
     */
    final void abortOutput(final Runnable restoreTraversal) {
        // Completion releases the registration even when the style throws. Another output may then reuse the buffer.
        if (pendingOutput == null) {
            return;
        }
        if (!pendingOutput.completionFailed) {
            ToStringStyle.releaseOutput(buffer, object, registration);
            if (restoreTraversal == null) {
                ToStringStyle.clearTraversal(buffer, traversal);
            }
        }
        if (restoreTraversal != null) {
            if (pendingOutput.interruptedDirectOutput) {
                ToStringStyle.retainTraversal(buffer, traversal);
            }
            restoreTraversal.run();
        }
    }

    /**
     * Appends to the {@code toString} a {@code boolean}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final boolean value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} a {@code boolean}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final boolean[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code byte}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final byte value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} a {@code byte}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final byte[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code char}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final char value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} a {@code char}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final char[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code double}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final double value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} a {@code double}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final double[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code float}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final float value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} a {@code float}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final float[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} an {@code int}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final int value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} an {@code int}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final int[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code long}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final long value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} a {@code long}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final long[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} an {@link Object}
     * value.
     *
     * @param obj  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final Object obj) {
        return appenTraversal(() -> style.append(buffer, null, obj, null));
    }

    /**
     * Appends to the {@code toString} an {@link Object}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final Object[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code short}
     * value.
     *
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final short value) {
        return appenTraversal(() -> style.append(buffer, null, value));
    }

    /**
     * Appends to the {@code toString} a {@code short}
     * array.
     *
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final short[] array) {
        return appenTraversal(() -> style.append(buffer, null, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code boolean}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final boolean value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} a {@code boolean}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code hashCode}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final boolean[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code boolean}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final boolean[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} an {@code byte}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final byte value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} a {@code byte} array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final byte[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code byte}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final byte[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} a {@code char}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final char value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} a {@code char}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final char[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code char}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final char[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} a {@code double}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final double value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} a {@code double}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final double[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code double}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final double[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} an {@code float}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final float value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} a {@code float}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final float[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code float}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final float[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} an {@code int}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final int value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} an {@code int}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final int[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} an {@code int}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final int[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} a {@code long}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final long value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} a {@code long}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final long[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code long}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final long[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} an {@link Object}
     * value.
     *
     * @param fieldName  The field name
     * @param obj  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final Object obj) {
        return appenTraversal(() -> style.append(buffer, fieldName, obj, null));
    }

    /**
     * Appends to the {@code toString} an {@link Object}
     * value.
     *
     * @param fieldName  The field name
     * @param obj  The value to add to the {@code toString}
     * @param fullDetail  {@code true} for detail,
     *  {@code false} for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final Object obj, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, obj, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} an {@link Object}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final Object[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} an {@link Object}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final Object[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends to the {@code toString} an {@code short}
     * value.
     *
     * @param fieldName  The field name
     * @param value  The value to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final short value) {
        return appenTraversal(() -> style.append(buffer, fieldName, value));
    }

    /**
     * Appends to the {@code toString} a {@code short}
     * array.
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final short[] array) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, null));
    }

    /**
     * Appends to the {@code toString} a {@code short}
     * array.
     *
     * <p>
     * A boolean parameter controls the level of detail to show.
     * Setting {@code true} will output the array in full. Setting
     * {@code false} will output a summary, typically the size of
     * the array.
     * </p>
     *
     * @param fieldName  The field name
     * @param array  The array to add to the {@code toString}
     * @param fullDetail  {@code true} for detail, {@code false}
     *  for summary info
     * @return {@code this} instance.
     */
    public ToStringBuilder append(final String fieldName, final short[] array, final boolean fullDetail) {
        return appenTraversal(() -> style.append(buffer, fieldName, array, Boolean.valueOf(fullDetail)));
    }

    /**
     * Appends with the same format as the default {@code Object toString()
     * } method. Appends the class name followed by
     * {@link System#identityHashCode(Object)}.
     *
     * @param srcObject  The {@link Object} whose class name and id to output
     * @return {@code this} instance.
     * @throws NullPointerException Thrown if {@code srcObject} is {@code null}.
     * @since 2.0
     */
    public ToStringBuilder appendAsObjectToString(final Object srcObject) {
        ObjectUtils.identityToString(getStringBuffer(), srcObject);
        return this;
    }

    /**
     * Append the {@code toString} from the superclass.
     *
     * <p>
     * This method assumes that the superclass uses the same {@link ToStringStyle}
     * as this one.
     * </p>
     *
     * <p>
     * If {@code superToString} is {@code null}, no change is made.
     * </p>
     *
     * @param superToString  The result of {@code super.toString()}
     * @return {@code this} instance.
     * @since 2.0
     */
    public ToStringBuilder appendSuper(final String superToString) {
        if (superToString != null) {
            appenTraversal(() -> style.appendSuper(buffer, superToString));
        }
        return this;
    }

    /**
     * Append the {@code toString} from another object.
     *
     * <p>
     * This method is useful where a class delegates most of the implementation of
     * its properties to another class. You can then call {@code toString()} on
     * the other class and pass the result into this method.
     * </p>
     *
     * <pre>
     *   private AnotherObject delegate;
     *   private String fieldInThisClass;
     *
     *   public String toString() {
     *     return new ToStringBuilder(this).
     *       appendToString(delegate.toString()).
     *       append(fieldInThisClass).
     *       toString();
     *   }</pre>
     *
     * <p>
     * This method assumes that the other object uses the same {@link ToStringStyle}
     * as this one.
     * </p>
     *
     * <p>
     * If the {@code toString} is {@code null}, no change is made.
     * </p>
     *
     * @param toString  The result of {@code toString()} on another object
     * @return {@code this} instance.
     * @since 2.0
     */
    public ToStringBuilder appendToString(final String toString) {
        if (toString != null) {
            appenTraversal(() -> style.appendToString(buffer, toString));
        }
        return this;
    }

    /**
     * Appends content while sharing visited objects with nested builders.
     *
     * @param appender the action that appends content.
     * @return {@code this} builder.
     */
    ToStringBuilder appenTraversal(final Runnable appender) {
        final boolean owner = startTraversal();
        boolean completed = false;
        try {
            appender.run();
            completed = true;
            return this;
        } finally {
            if (!completed) {
                recordFailure(false);
            }
            ToStringStyle.endTraversal(buffer, traversal, owner, !completed);
        }
    }

    /**
     * Returns the String that was build as an object representation. The
     * default implementation utilizes the {@link #toString()} implementation.
     *
     * @return The String {@code toString}
     * @see #toString()
     * @since 3.0
     */
    @Override
    public String build() {
        return toString();
    }

    /**
     * Completes the output and releases the traversal even if a field or the style fails to render.
     *
     * @param output the action that completes the output.
     * @return the completed output.
     */
    final String completeTraversal(final Supplier<String> output) {
        final boolean owner = startTraversal();
        final ToStringStyle.RootRegistration current = ToStringStyle.getRootRegistration(object);
        final StringBuffer previous = current == null ? null : current.setCompletingBuffer(buffer);
        try {
            final String result = output.get();
            pendingOutput = null;
            return result;
        } catch (final RuntimeException | Error ex) {
            recordFailure(true);
            ToStringStyle.restoreRoot(object, current);
            ToStringStyle.releaseRoot(object, registration);
            throw ex;
        } finally {
            if (registration == null && object != null) {
                ToStringStyle.closeOutput(buffer, object);
            }
            if (current != null) {
                current.setCompletingBuffer(previous);
            }
            ToStringStyle.endTraversal(buffer, traversal, owner, true);
        }
    }

    /**
     * Runs the constructor setters and rolls back the output if a setter fails.
     *
     * @param restoreTraversal restores earlier visits, or {@code null} for a new traversal.
     * @param setters the setters to run in order.
     */
    final void configure(final Runnable restoreTraversal, final Runnable setters) {
        pendingOutput = new PendingOutput();
        boolean configured = false;
        try {
            setters.run();
            configured = true;
        } finally {
            if (!configured) {
                abortOutput(restoreTraversal);
            }
            pendingOutput = null;
        }
    }

    /**
     * Gets the {@link Object} being output.
     *
     * @return The object being output.
     * @since 2.0
     */
    public Object getObject() {
        return object;
    }

    /**
     * Gets the {@link StringBuffer} being populated.
     *
     * @return The {@link StringBuffer} being populated
     */
    public StringBuffer getStringBuffer() {
        return buffer;
    }

    /**
     * Gets the {@link ToStringStyle} being used.
     *
     * @return The {@link ToStringStyle} being used
     * @since 2.0
     */
    public ToStringStyle getStyle() {
        return style;
    }

    /**
     * Gets the traversal state associated with this builder's output buffer.
     *
     * @return the traversal state, never {@code null}.
     */
    ToStringStyle.Traversal getTraversal() {
        return traversal;
    }

    /**
     * Tests whether the output matches the one started by the constructor, even when a subclass overrides the getters.
     *
     * @param style the style being used.
     * @param buffer the buffer being written.
     * @param value the value being rendered.
     * @return whether this is the original root output.
     */
    final boolean isRootOutput(final ToStringStyle style, final StringBuffer buffer, final Object value) {
        return this.style == style && this.buffer == buffer && object == value;
    }

    /**
     * Records which resources a failed operation releases before the enclosing output can be abandoned.
     *
     * @param completing whether the operation was completing the output.
     */
    private void recordFailure(final boolean completing) {
        if (pendingOutput != null) {
            if (completing) {
                pendingOutput.completionFailed = true;
            }
            if (ToStringStyle.isDirectTraversal(buffer, traversal)) {
                pendingOutput.interruptedDirectOutput = true;
            }
        }
    }

    /**
     * Starts or joins the active traversal using this builder's earlier appends.
     *
     * @return whether this builder owns the active traversal.
     */
    boolean startTraversal() {
        return ToStringStyle.startTraversal(traversal);
    }

    /**
     * Returns the built {@code toString}.
     *
     * <p>
     * This method appends the end of data indicator, and can only be called once.
     * Use {@link #getStringBuffer} to get the current string state.
     * </p>
     *
     * <p>
     * If the object is {@code null}, this method appends the style's null text to the buffer.
     * </p>
     *
     * @return The contents of the completed buffer.
     */
    @Override
    public String toString() {
        return completeTraversal(this::toStringInTraversal);
    }

    /**
     * Completes the output within the caller's active traversal.
     *
     * @return The contents of the completed buffer.
     */
    final String toStringInTraversal() {
        if (getObject() == null) {
            getStringBuffer().append(getStyle().getNullText());
        } else {
            style.appendEnd(getStringBuffer(), getObject());
        }
        return getStringBuffer().toString();
    }

    /**
     * Completes a root value whose formatter supplied both delimiters.
     *
     * @return the contents of the completed buffer.
     */
    final String toStringRootValue() {
        // Read the buffer first. If that fails, completeTraversal releases this builder's share of the root.
        final String result = getStringBuffer().toString();
        ToStringStyle.releaseRoot(object, registration);
        return result;
    }
}
