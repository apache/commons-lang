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
import java.lang.ref.Reference;
import java.lang.ref.ReferenceQueue;
import java.lang.ref.WeakReference;
import java.lang.reflect.Array;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Set;
import java.util.WeakHashMap;

import org.apache.commons.lang3.CharUtils;
import org.apache.commons.lang3.ClassUtils;
import org.apache.commons.lang3.ObjectUtils;
import org.apache.commons.lang3.StringEscapeUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.Strings;

/**
 * Controls {@link String} formatting for {@link ToStringBuilder}. The main public interface is always via {@link ToStringBuilder}.
 *
 * <p>
 * These classes are intended to be used as <em>singletons</em>. There is no need to instantiate a new style each time. A program will generally use one of the
 * predefined constants on this class. Alternatively, the {@link StandardToStringStyle} class can be used to set the individual settings. Thus most styles can
 * be achieved without subclassing.
 * </p>
 *
 * <p>
 * If required, a subclass can override as many or as few of the methods as it requires. Each object type (from {@code boolean} to {@code long} to
 * {@link Object} to {@code int[]}) has its own methods to output it. Most have two versions, detail and summary.
 *
 * <p>
 * For example, the detail version of the array based methods will output the whole array, whereas the summary method will just output the array length.
 * </p>
 *
 * <p>
 * If you want to format the output of certain objects, such as dates, you must create a subclass and override a method.
 * </p>
 *
 * <pre>
 * public class MyStyle extends ToStringStyle {
 *
 *     protected void appendDetail(StringBuffer buffer, String fieldName, Object value) {
 *         if (value instanceof Date) {
 *             value = new SimpleDateFormat("yyyy-MM-dd").format(value);
 *         }
 *         buffer.append(value);
 *     }
 * }
 * </pre>
 *
 * @since 1.0
 */
@SuppressWarnings("deprecation") // StringEscapeUtils
public abstract class ToStringStyle implements Serializable {

    /**
     * Formats an array using a type-specific detail or summary method on the supplied style.
     *
     * @param <T> the array type.
     */
    @FunctionalInterface
    private interface ArrayAppender<T> {

        /**
         * Appends the array to the buffer.
         *
         * @param style the style to use.
         * @param buffer the buffer to populate.
         * @param fieldName the field name.
         * @param array the non-null array.
         */
        void append(ToStringStyle style, StringBuffer buffer, String fieldName, T array);
    }

    /**
     * Default {@link ToStringStyle}.
     *
     * <p>
     * This is an inner class rather than using {@link StandardToStringStyle} to ensure its immutability.
     * </p>
     */
    private static final class DefaultToStringStyle extends ToStringStyle {

        /**
         * Required for serialization support.
         *
         * @see Serializable
         */
        private static final long serialVersionUID = 1L;

        /**
         * Constructs a new instance.
         *
         * <p>
         * Use the static constant rather than instantiating.
         * </p>
         */
        DefaultToStringStyle() {
        }

        /**
         * Ensure Singleton after serialization.
         *
         * @return The singleton.
         */
        private Object readResolve() {
            return DEFAULT_STYLE;
        }
    }

    /**
     * {@link ToStringStyle} that outputs with JSON format.
     *
     * <p>
     * This is an inner class rather than using {@link StandardToStringStyle} to ensure its immutability.
     * </p>
     *
     * @since 3.4
     * @see <a href="https://www.json.org/">json.org</a>
     */
    private static final class JsonToStringStyle extends ToStringStyle {

        private static final long serialVersionUID = 1L;
        private static final String FIELD_NAME_QUOTE = "\"";

        /**
         * Constructs a new instance.
         *
         * <p>
         * Use the static constant rather than instantiating.
         * </p>
         */
        JsonToStringStyle() {
            setUseClassName(false);
            setUseIdentityHashCode(false);
            setContentStart("{");
            setContentEnd("}");
            setArrayStart("[");
            setArrayEnd("]");
            setFieldSeparator(",");
            setFieldNameValueSeparator(":");
            setNullText("null");
            setSummaryObjectStartText("\"<");
            setSummaryObjectEndText(">\"");
            setSizeStartText("\"<size=");
            setSizeEndText(">\"");
        }

        @Override
        protected void appendCyclicObject(final StringBuffer buffer, final String fieldName, final Object value) {
            appendValueAsString(buffer, ObjectUtils.identityToString(value));
        }

        @Override
        protected void appendDetail(final StringBuffer buffer, final String fieldName, final char value) {
            appendValueAsString(buffer, String.valueOf(value));
        }

        @Override
        protected void appendDetail(final StringBuffer buffer, final String fieldName, final Collection<?> coll) {
            if (coll == null) {
                appendNullText(buffer, fieldName);
                return;
            }
            buffer.append(getArrayStart());
            int i = 0;
            for (final Object item : coll) {
                appendDetail(buffer, fieldName, i++, item);
            }
            buffer.append(getArrayEnd());
        }

        @Override
        protected void appendDetail(final StringBuffer buffer, final String fieldName, final double value) {
            if (!appendNonFinite(buffer, value)) {
                super.appendDetail(buffer, fieldName, value);
            }
        }

        @Override
        protected void appendDetail(final StringBuffer buffer, final String fieldName, final float value) {
            if (!appendNonFinite(buffer, value)) {
                super.appendDetail(buffer, fieldName, value);
            }
        }

        @Override
        protected void appendDetail(final StringBuffer buffer, final String fieldName, final Map<?, ?> map) {
            if (map == null) {
                appendNullText(buffer, fieldName);
                return;
            }
            appendContentStart(buffer);
            // A map entry can inspect the buffer. Read its key before the separator and its value after the field name.
            boolean first = true;
            for (final Entry<?, ?> entry : map.entrySet()) {
                final String key = Objects.toString(entry.getKey(), null);
                if (key != null) {
                    if (!first) {
                        appendFieldSeparator(buffer);
                    }
                    first = false;
                    appendFieldStart(buffer, key);
                    super.appendFieldValue(buffer, key, entry.getValue(), Boolean.TRUE);
                }
            }
            appendContentEnd(buffer);
        }

        @Override
        protected void appendDetail(final StringBuffer buffer, final String fieldName, final Object value) {
            if (value == null) {
                appendNullText(buffer, fieldName);
                return;
            }
            if (value instanceof CharSequence || value instanceof Character) {
                appendValueAsString(buffer, value.toString());
                return;
            }
            if ((value instanceof Double || value instanceof Float) && appendNonFinite(buffer, ((Number) value).doubleValue())) {
                return;
            }
            if (value instanceof Number || value instanceof Boolean) {
                buffer.append(value);
                return;
            }
            final String valueAsString = value.toString();
            if (isJsonObject(valueAsString) || isJsonArray(valueAsString)) {
                buffer.append(valueAsString);
                return;
            }
            appendValueAsString(buffer, valueAsString);
        }

        @Override
        protected void appendFieldStart(final StringBuffer buffer, final String fieldName) {
            appendFieldStart(buffer, fieldName, Boolean.TRUE);
        }

        @Override
        void appendFieldStart(final StringBuffer buffer, final String fieldName, final Boolean fullDetail) {
            if (fieldName == null) {
                throw new UnsupportedOperationException("Field names are mandatory when using JsonToStringStyle");
            }
            if (!isFullDetail(fullDetail)) {
                throw new UnsupportedOperationException("FullDetail must be true when using JsonToStringStyle");
            }
            super.appendFieldStart(buffer, FIELD_NAME_QUOTE + escapeJson(fieldName) + FIELD_NAME_QUOTE);
        }

        /**
         * Quotes non-finite values, which have the same text for {@code float} and {@code double}.
         *
         * @param buffer the buffer to populate.
         * @param value the floating-point value to check.
         * @return whether the value was written as a JSON string.
         */
        private boolean appendNonFinite(final StringBuffer buffer, final double value) {
            if (Double.isFinite(value)) {
                return false;
            }
            appendValueAsString(buffer, Double.toString(value));
            return true;
        }

        @Override
        boolean appendRootArray(final StringBuffer buffer, final Object array) {
            final String opening = getContentStart();
            if (!Strings.CS.endsWith(buffer, opening)) {
                return super.appendRootArray(buffer, array);
            }
            final int start = buffer.length();
            appendReflectedArray(buffer, array);
            // Keep the opening brace until the array succeeds so a builder override can recover from a failed append.
            buffer.delete(start - opening.length(), start);
            return true;
        }

        /**
         * Appends the given String enclosed in double-quotes to the given StringBuffer.
         *
         * @param buffer The StringBuffer to append the value to.
         * @param value  The value to append.
         */
        private void appendValueAsString(final StringBuffer buffer, final String value) {
            buffer.append('"').append(escapeJson(value)).append('"');
        }

        private String escapeJson(final String input) {
            return StringEscapeUtils.ESCAPE_JSON.translate(input);
        }

        private boolean isJsonArray(final String valueAsString) {
            return valueAsString.startsWith(getArrayStart()) && valueAsString.endsWith(getArrayEnd());
        }

        private boolean isJsonObject(final String valueAsString) {
            return valueAsString.startsWith(getContentStart()) && valueAsString.endsWith(getContentEnd());
        }

        /**
         * Ensure Singleton after serialization.
         *
         * @return The singleton.
         */
        private Object readResolve() {
            return JSON_STYLE;
        }
    }

    /**
     * {@link ToStringStyle} that outputs on multiple lines.
     *
     * <p>
     * This is an inner class rather than using {@link StandardToStringStyle} to ensure its immutability.
     * </p>
     */
    private static final class MultiLineToStringStyle extends ToStringStyle {

        private static final long serialVersionUID = 1L;

        /**
         * Constructs a new instance.
         *
         * <p>
         * Use the static constant rather than instantiating.
         * </p>
         */
        MultiLineToStringStyle() {
            setContentStart("[");
            setFieldSeparator(System.lineSeparator() + "  ");
            setFieldSeparatorAtStart(true);
            setContentEnd(System.lineSeparator() + "]");
        }

        /**
         * Ensure Singleton after serialization.
         *
         * @return The singleton.
         */
        private Object readResolve() {
            return MULTI_LINE_STYLE;
        }
    }

    /**
     * {@link ToStringStyle} that does not print out the class name and identity hash code but prints content start and field names.
     *
     * <p>
     * This is an inner class rather than using {@link StandardToStringStyle} to ensure its immutability.
     * </p>
     */
    private static final class NoClassNameToStringStyle extends ToStringStyle {

        private static final long serialVersionUID = 1L;

        /**
         * Constructs a new instance.
         *
         * <p>
         * Use the static constant rather than instantiating.
         * </p>
         */
        NoClassNameToStringStyle() {
            setUseClassName(false);
            setUseIdentityHashCode(false);
        }

        /**
         * Ensure Singleton after serialization.
         *
         * @return The singleton
         */
        private Object readResolve() {
            return NO_CLASS_NAME_STYLE;
        }
    }

    /**
     * {@link ToStringStyle} that does not print out the field names.
     *
     * <p>
     * This is an inner class rather than using {@link StandardToStringStyle} to ensure its immutability.
     * </p>
     */
    private static final class NoFieldNameToStringStyle extends ToStringStyle {

        private static final long serialVersionUID = 1L;

        /**
         * Constructs a new instance.
         *
         * <p>
         * Use the static constant rather than instantiating.
         * </p>
         */
        NoFieldNameToStringStyle() {
            setUseFieldNames(false);
        }

        /**
         * Ensure Singleton after serialization.
         *
         * @return The singleton
         */
        private Object readResolve() {
            return NO_FIELD_NAMES_STYLE;
        }
    }

    /**
     * {@link ToStringStyle} that prints out the short class name and no identity hash code.
     *
     * <p>
     * This is an inner class rather than using {@link StandardToStringStyle} to ensure its immutability.
     * </p>
     */
    private static final class ShortPrefixToStringStyle extends ToStringStyle {

        private static final long serialVersionUID = 1L;

        /**
         * Constructs a new instance.
         *
         * <p>
         * Use the static constant rather than instantiating.
         * </p>
         */
        ShortPrefixToStringStyle() {
            setUseShortClassName(true);
            setUseIdentityHashCode(false);
        }

        /**
         * Ensure {@code Singleton} after serialization.
         *
         * @return The singleton.
         */
        private Object readResolve() {
            return SHORT_PREFIX_STYLE;
        }
    }

    /**
     * {@link ToStringStyle} that does not print out the class name, identity hash code, content start or field name.
     *
     * <p>
     * This is an inner class rather than using {@link StandardToStringStyle} to ensure its immutability.
     * </p>
     */
    private static final class SimpleToStringStyle extends ToStringStyle {

        private static final long serialVersionUID = 1L;

        /**
         * Constructs a new instance.
         *
         * <p>
         * Use the static constant rather than instantiating.
         * </p>
         */
        SimpleToStringStyle() {
            setUseClassName(false);
            setUseIdentityHashCode(false);
            setUseFieldNames(false);
            setContentStart(StringUtils.EMPTY);
            setContentEnd(StringUtils.EMPTY);
        }

        /**
         * Ensure <code>Singleton</code> after serialization.
         *
         * @return The singleton
         */
        private Object readResolve() {
            return SIMPLE_STYLE;
        }
    }

    /**
     * One output's share of a root. A style can register the root more than once or omit registration altogether.
     */
    private static final class Output extends WeakReference<Object> {
        private final boolean builder;
        private RootRegistration registration;

        /**
         * Associates the output with its root without keeping the object alive.
         *
         * @param root the object being formatted.
         * @param builder whether a builder will close the output independently of the style.
         */
        private Output(final Object root, final boolean builder) {
            super(root);
            this.builder = builder;
        }

        /**
         * Releases this output's share of the root registration.
         *
         * @param root the object being formatted.
         */
        private void release(final Object root) {
            releaseRoot(root, registration);
            registration = null;
        }
    }

    /**
     * Tracks outputs sharing one registration of a root. A later registration of the same object has its own identity.
     */
    static final class RootRegistration extends WeakReference<Object> {

        private StringBuffer completing;
        private int count;

        /**
         * Preserves an existing registration, for example from an enclosing style formatting a field.
         *
         * @param root the object being formatted.
         * @param registered whether the root is already registered.
         */
        private RootRegistration(final Object root, final boolean registered) {
            super(root);
            count = registered ? 1 : 0;
        }

        /**
         * Sets the buffer whose style can end this registration.
         *
         * @param buffer the buffer being completed, or {@code null} when completion ends.
         * @return the enclosing buffer, if any.
         */
        StringBuffer setCompletingBuffer(final StringBuffer buffer) {
            final StringBuffer previous = completing;
            completing = buffer;
            return previous;
        }
    }

    /**
     * Tracks root registrations without retaining objects removed through the public registry.
     */
    private static final class RootRegistry {

        private ReferenceQueue<Object> collected;
        private Map<StringBuffer, Output> outputs;
        private Map<VisitedReference, RootRegistration> registrations;
        private RootRegistration single;

        /**
         * The registration of the output being started, or {@code null} for a null root or an output tracked by buffer.
         */
        private RootRegistration starting;

        /**
         * The buffer being started, including when a style delegates to another style.
         */
        private StringBuffer startingBuffer;

        /**
         * The builder's style until it enters {@link ToStringStyle#appendStart(StringBuffer, Object)}.
         */
        private ToStringStyle startingStyle;

        /**
         * Gets a registration by object identity, including one whose style has not yet registered the root.
         *
         * @param root the object being formatted.
         * @return the registration, or {@code null}.
         */
        private RootRegistration get(final Object root) {
            if (registrations == null) {
                return single != null && single.get() == root ? single : null;
            }
            return registrations.get(new VisitedReference(root, null));
        }

        /**
         * Finds the output tracking this root on the given buffer.
         *
         * @param buffer the output buffer.
         * @param root the object being formatted.
         * @return the matching output, or {@code null}.
         */
        private Output getOutput(final StringBuffer buffer, final Object root) {
            final Output output = outputs == null ? null : outputs.get(buffer);
            return output != null && output.get() == root ? output : null;
        }

        /**
         * Tests whether a callback is writing the opening elements of the current output.
         *
         * @param buffer the output buffer.
         * @param root the object being formatted.
         * @return whether this buffer and root belong to the current start.
         */
        private boolean isStarting(final StringBuffer buffer, final Object root) {
            return startingBuffer == buffer && (starting != null ? starting.get() == root : getOutput(buffer, root) != null);
        }

        /**
         * Adds a registration and discards entries whose roots have been collected.
         *
         * @param root the object being formatted.
         * @param registration the registration to associate with the object.
         */
        private void put(final Object root, final RootRegistration registration) {
            if (registrations == null) {
                // Most outputs have one root. Allocate the index only when distinct roots overlap.
                final Object first = single == null ? null : single.get();
                if (first == null || first == root) {
                    single = registration;
                    return;
                }
                collected = new ReferenceQueue<>();
                registrations = new HashMap<>();
                registrations.put(new VisitedReference(first, collected), single);
                single = null;
            } else {
                removeCollected(collected, registrations.keySet());
            }
            registrations.put(new VisitedReference(root, collected), registration);
        }

        /**
         * Joins the registration at most once per buffer.
         *
         * @param buffer the output buffer.
         * @param root the object being formatted.
         */
        private void registerOutput(final StringBuffer buffer, final Object root) {
            final Output output = getOutput(buffer, root);
            if (output != null) {
                if (output.registration == null || !isRegistered(root)) {
                    output.registration = registerRoot(root);
                }
            } else if (starting != null && starting.get() == root && get(root) == null) {
                // A nested output ended the old registration. Its owners have no share in this one.
                starting = registerRoot(root);
            }
        }

        /**
         * Joins an existing registration or starts a new one for this output.
         *
         * @param root the object being formatted.
         * @return the output's registration.
         */
        private RootRegistration registerRoot(final Object root) {
            final boolean registered = isRegistered(root);
            // A caller may have removed the previous registration through getRegistry().
            RootRegistration registration = registered ? get(root) : null;
            if (registration == null) {
                registration = new RootRegistration(root, registered);
                put(root, registration);
            }
            registration.count++;
            return registration;
        }

        /**
         * Starts tracking an output.
         *
         * <p>
         * Outputs tracked by buffer join the registration when the style writes the root to that buffer.
         * </p>
         *
         * @param buffer the output buffer.
         * @param root the object being formatted.
         * @param builder whether a builder will close this output.
         * @param part whether the builder formats one part of a larger output.
         * @return the registration, or {@code null} for a null root or an output tracked by buffer.
         */
        private RootRegistration registerRoot(final StringBuffer buffer, final Object root, final boolean builder, final boolean part) {
            if (root == null) {
                return null;
            }
            if (!part && !sharesRoot(buffer, root)) {
                return registerRoot(root);
            }
            if (outputs == null) {
                // A diff normally needs just two buffers.
                outputs = new WeakHashMap<>(4);
            }
            outputs.put(buffer, new Output(root, builder));
            return null;
        }

        /**
         * Releases this buffer's share. A style can write after calling {@code super.appendEnd()}, so a builder closes its buffer separately.
         *
         * @param buffer the output buffer.
         * @param root the object being formatted.
         * @param close whether the builder is closing the buffer.
         * @return whether the buffer belongs to a tracked output.
         */
        private boolean releaseOutput(final StringBuffer buffer, final Object root, final boolean close) {
            final Output output = getOutput(buffer, root);
            if (output == null) {
                return false;
            }
            if (close || !output.builder) {
                outputs.remove(buffer);
                if (outputs.isEmpty()) {
                    outputs = null;
                }
            }
            removeIfEmpty();
            output.release(root);
            return true;
        }

        /**
         * Removes a root and releases the thread's registry when empty.
         *
         * @param root the object to remove.
         * @return the removed registration, or {@code null}.
         */
        private RootRegistration remove(final Object root) {
            final RootRegistration registration;
            if (registrations == null) {
                registration = get(root);
                if (registration != null) {
                    single = null;
                }
            } else {
                registration = registrations.remove(new VisitedReference(root, null));
            }
            removeIfEmpty();
            return registration;
        }

        /**
         * Releases the thread's state when all roots and output buffers have been released.
         */
        private void removeIfEmpty() {
            if (startingBuffer == null && starting == null && outputs == null && single == null && (registrations == null || registrations.isEmpty())) {
                ROOTS.remove();
            }
        }

        /**
         * Tests whether a new output shares its root with a builder that is tracking the root by buffer.
         *
         * @param buffer the new output buffer.
         * @param root the object being formatted.
         * @return whether the new output needs its own share of the registration.
         */
        private boolean sharesRoot(final StringBuffer buffer, final Object root) {
            if (outputs == null || outputs.containsKey(buffer)) {
                return false;
            }
            for (final Output output : outputs.values()) {
                if (output.builder && output.get() == root) {
                    return true;
                }
            }
            return false;
        }
    }

    /**
     * Visited objects belonging to one output buffer.
     *
     * <p>
     * Weak identity keys prevent visited objects that refer back to the output buffer from keeping a weakly registered buffer alive.
     * </p>
     */
    static final class Traversal {

        private ReferenceQueue<Object> collected;

        private Set<VisitedReference> visited;

        /**
         * Marks an object as visited for this traversal.
         *
         * @param value the non-null object to mark.
         * @return {@code true} if this is the first visit to the object.
         */
        boolean add(final Object value) {
            if (visited == null) {
                collected = new ReferenceQueue<>();
                visited = new HashSet<>();
            } else {
                removeCollected(collected, visited);
            }
            return visited.add(new VisitedReference(value, collected));
        }

        private void addAll(final Traversal other) {
            if (other.visited != null) {
                removeCollected(other.collected, other.visited);
                for (final VisitedReference reference : other.visited) {
                    final Object value = reference.get();
                    if (value != null) {
                        add(value);
                    }
                }
            }
        }

        /**
         * Tests whether an object has been visited without marking it.
         *
         * @param value the non-null object to look up.
         * @return {@code true} if the object was already visited in this traversal.
         */
        boolean contains(final Object value) {
            if (visited == null) {
                return false;
            }
            removeCollected(collected, visited);
            return visited.contains(new VisitedReference(value, null));
        }

        /**
         * Saves earlier visits when starting a nested output.
         *
         * @return a copy of the traversal, or {@code null} if there are no visits to restore.
         */
        private Traversal copyIfVisited() {
            if (visited == null) {
                return null;
            }
            final Traversal copy = new Traversal();
            copy.addAll(this);
            return copy;
        }

        Set<VisitedReference> getVisited() {
            return visited;
        }

        /**
         * Restores the saved visits and their matching reference queue.
         *
         * @param previous the saved traversal, or {@code null} to clear all visits.
         */
        private void restore(final Traversal previous) {
            visited = previous == null ? null : previous.visited;
            collected = previous == null ? null : previous.collected;
        }
    }

    /**
     * A weak identity key that does not invoke a visited object's {@code equals()} or {@code hashCode()}.
     */
    private static final class VisitedReference extends WeakReference<Object> {

        private final int hashCode;

        private VisitedReference(final Object value, final ReferenceQueue<Object> queue) {
            super(value, queue);
            hashCode = System.identityHashCode(value);
        }

        @Override
        public boolean equals(final Object other) {
            if (this == other) {
                return true;
            }
            if (!(other instanceof VisitedReference)) {
                return false;
            }
            final Object value = get();
            return value != null && value == ((VisitedReference) other).get();
        }

        @Override
        public int hashCode() {
            return hashCode;
        }
    }

    /**
     * Serialization version ID.
     */
    private static final long serialVersionUID = -2587890625525655916L;

    /**
     * The default toString style. Using the {@code Person} example from {@link ToStringBuilder}, the output would look like this:
     *
     * <pre>
     * Person@182f0db[name=John Doe,age=33,smoker=false]
     * </pre>
     */
    public static final ToStringStyle DEFAULT_STYLE = new DefaultToStringStyle();

    /**
     * The multi line toString style. Using the {@code Person} example from {@link ToStringBuilder}, the output would look like this:
     *
     * <pre>
     * Person@182f0db[
     *   name=John Doe
     *   age=33
     *   smoker=false
     * ]
     * </pre>
     */
    public static final ToStringStyle MULTI_LINE_STYLE = new MultiLineToStringStyle();

    /**
     * The no field names toString style. Using the {@code Person} example from {@link ToStringBuilder}, the output would look like this:
     *
     * <pre>
     * Person@182f0db[John Doe,33,false]
     * </pre>
     */
    public static final ToStringStyle NO_FIELD_NAMES_STYLE = new NoFieldNameToStringStyle();

    /**
     * The short prefix toString style. Using the {@code Person} example from {@link ToStringBuilder}, the output would look like this:
     *
     * <pre>
     * Person[name=John Doe,age=33,smoker=false]
     * </pre>
     *
     * @since 2.1
     */
    public static final ToStringStyle SHORT_PREFIX_STYLE = new ShortPrefixToStringStyle();

    /**
     * The simple toString style. Using the {@code Person} example from {@link ToStringBuilder}, the output would look like this:
     *
     * <pre>
     * John Doe,33,false
     * </pre>
     */
    public static final ToStringStyle SIMPLE_STYLE = new SimpleToStringStyle();

    /**
     * The no class name toString style. Using the {@code Person} example from {@link ToStringBuilder}, the output would look like this:
     *
     * <pre>
     * [name=John Doe,age=33,smoker=false]
     * </pre>
     *
     * @since 3.4
     */
    public static final ToStringStyle NO_CLASS_NAME_STYLE = new NoClassNameToStringStyle();

    /**
     * The JSON toString style. Using the {@code Person} example from {@link ToStringBuilder}, the output would look like this:
     *
     * <pre>
     * {"name": "John Doe", "age": 33, "smoker": true}
     * </pre>
     * <p>
     * Values implementing {@link CharSequence}, including {@link String}, {@link StringBuilder}, and {@link StringBuffer}, are quoted and escaped as JSON
     * strings, even when their text resembles a JSON object or array.
     * </p>
     *
     * <p>
     * For primitive and boxed {@code float} and {@code double} values, this style writes finite values as JSON numbers and non-finite values as the
     * JSON strings {@code "NaN"}, {@code "Infinity"}, and {@code "-Infinity"}.
     * </p>
     *
     * <p>
     * When {@link ReflectionToStringBuilder} formats an array as the root value, this style writes a JSON array. Named array fields remain properties
     * of the enclosing JSON object.
     * </p>
     *
     * <p>
     * When this style detects a cyclic reference, it writes the object's {@linkplain ObjectUtils#identityToString(Object) identity} as a JSON string.
     * </p>
     *
     * <p>
     * Non-ASCII characters in field names and string values may be represented using Unicode escapes. For example,
     * <code>{"a":"&#92;u6D4B&#92;u8BD5"}</code> and <code>{"a":"\u6D4B\u8BD5"}</code> represent the same value. This style produces JSON text;
     * a JSON parser decodes the escape sequences to recover the original characters. Quotes, backslashes, and control characters are also escaped
     * as required by JSON.
     * </p>
     *
     * <p>
     * <strong>Note:</strong> Since field names are mandatory in JSON, this ToStringStyle will throw an {@link UnsupportedOperationException} if no field name
     * is passed in while appending. Furthermore This ToStringStyle will only generate valid JSON if referenced objects also produce JSON when calling
     * {@code toString()} on them.
     * </p>
     *
     * @since 3.4
     * @see <a href="https://www.json.org/">json.org</a>
     */
    public static final ToStringStyle JSON_STYLE = new JsonToStringStyle();

    /**
     * Tracks arrays whose elements are being formatted. The registry also contains builder roots, which may still need their first rendering.
     */
    private static final CycleGuard.ForObjects ARRAY_GUARD = CycleGuard.ofObjects();

    /**
     * A registry of objects used by {@code reflectionToString} methods to detect cyclical object references and avoid infinite loops.
     * Identity-based comparison is required so that cyclic objects (for example, an ArrayList whose hashCode() would recurse) can be
     * registered and looked up without triggering infinite recursion through equals/hashCode.
     */
    private static final ThreadLocal<IdentityHashMap<Object, Object>> REGISTRY = ThreadLocal.withInitial(IdentityHashMap::new);
    /*
     * Note that objects of this class are generally shared between threads, so an instance variable would not be suitable here.
     *
     * In normal use the registry should always be left empty, because the caller should call toString() which will clean up.
     *
     * See LANG-792
     */

    /**
     * Tracks builder registrations separately from the public cycle registry.
     */
    private static final ThreadLocal<RootRegistry> ROOTS = new ThreadLocal<>();

    /**
     * Traversals opened by direct style calls and retained until {@link #appendEnd(StringBuffer, Object)}.
     */
    private static final ThreadLocal<Map<StringBuffer, Traversal>> DIRECT_TRAVERSALS = new ThreadLocal<>();

    /**
     * The traversal shared by synchronous nested builders and style callbacks in this thread.
     */
    private static final ThreadLocal<Traversal> TRAVERSAL_ACTIVE = new ThreadLocal<>();

    /**
     * Weak associations between output buffers and their traversal state.
     *
     * <p>
     * Builders retain their own traversal state between appends. Weak keys and values allow abandoned builders and their visited objects to be collected
     * without waiting for unrelated entries in {@link #REGISTRY} to disappear. Direct style calls on a builder's buffer find the same state here.
     * </p>
     */
    private static final ThreadLocal<Map<StringBuffer, WeakReference<Traversal>>> TRAVERSALS = new ThreadLocal<>();

    /**
     * Releases completed output state unless it is shared with an active enclosing traversal.
     *
     * @param buffer the completed output buffer.
     * @param traversal its traversal state.
     */
    static void clearTraversal(final StringBuffer buffer, final Traversal traversal) {
        if (traversal != TRAVERSAL_ACTIVE.get()) {
            traversal.restore(null);
            final Map<StringBuffer, Traversal> direct = DIRECT_TRAVERSALS.get();
            if (direct != null) {
                direct.remove(buffer);
                if (direct.isEmpty()) {
                    DIRECT_TRAVERSALS.remove();
                }
            }
        }
    }

    /**
     * Releases the output even when formatting failed before the style could finish.
     *
     * @param buffer the output buffer.
     * @param root the object being formatted.
     */
    static void closeOutput(final StringBuffer buffer, final Object root) {
        final RootRegistry roots = ROOTS.get();
        if (roots != null) {
            roots.releaseOutput(buffer, root, true);
        }
    }

    /**
     * Ends the active traversal if the caller started it.
     *
     * @param owner whether the caller started the traversal.
     */
    static void endStyleTraversal(final boolean owner) {
        if (owner) {
            TRAVERSAL_ACTIVE.remove();
        }
    }

    /**
     * Ends a builder traversal, retaining marks only for successful appends.
     *
     * @param buffer the builder's output buffer.
     * @param traversal the builder's traversal state.
     * @param owner whether the builder started the active traversal.
     * @param clear whether the builder completed or an append failed.
     */
    static void endTraversal(final StringBuffer buffer, final Traversal traversal, final boolean owner, final boolean clear) {
        endStyleTraversal(owner);
        if (clear) {
            clearTraversal(buffer, traversal);
        }
    }

    /**
     * Finds existing traversal state without creating it.
     *
     * @param buffer the output buffer.
     * @return its traversal state, or {@code null}.
     */
    private static Traversal findTraversal(final StringBuffer buffer) {
        final Map<StringBuffer, WeakReference<Traversal>> traversals = TRAVERSALS.get();
        final WeakReference<Traversal> reference = traversals == null ? null : traversals.get(buffer);
        return reference == null ? null : reference.get();
    }

    /**
     * Gets the active traversal for the current thread.
     *
     * @return the active traversal, or {@code null} if no traversal is active.
     */
    static Traversal getActiveTraversal() {
        return TRAVERSAL_ACTIVE.get();
    }

    static ThreadLocal<Map<StringBuffer, Traversal>> getDirectTraversals() {
        return DIRECT_TRAVERSALS;
    }

    /**
     * Gets the end of an identity hash code written by {@link #appendIdentityHashCode(StringBuffer, Object)}.
     *
     * @param source the formatted object.
     * @param start the candidate position of the at sign.
     * @return the index after the hexadecimal digits, or -1 if there is no identity hash code at this position.
     */
    private static int getIdentityHashCodeEnd(final String source, final int start) {
        if (!source.startsWith("@", start)) {
            return -1;
        }
        int end = start + 1;
        while (end < source.length() && CharUtils.isHex(source.charAt(end))) {
            end++;
        }
        return end == start + 1 ? -1 : end;
    }

    /**
     * Gets the registry of objects being traversed by the {@code reflectionToString} methods in the current thread.
     *
     * @return Set the registry of objects being traversed.
     */
    public static Map<Object, Object> getRegistry() {
        return REGISTRY.get();
    }

    /**
     * Gets the current registration of the root.
     *
     * @param root the object being formatted.
     * @return the current registration or {@code null}.
     */
    static RootRegistration getRootRegistration(final Object root) {
        final RootRegistry roots = ROOTS.get();
        return roots == null || root == null || !isRegistered(root) ? null : roots.get(root);
    }

    /**
     * Gets traversal state for an output buffer, sharing an enclosing traversal when necessary.
     *
     * @param buffer the output buffer.
     * @return its traversal state.
     */
    static Traversal getTraversal(final StringBuffer buffer) {
        Traversal traversal = findTraversal(buffer);
        if (traversal == null) {
            traversal = TRAVERSAL_ACTIVE.get();
            if (traversal == null) {
                traversal = new Traversal();
            }
            Map<StringBuffer, WeakReference<Traversal>> traversals = TRAVERSALS.get();
            if (traversals == null) {
                traversals = new WeakHashMap<>();
                TRAVERSALS.set(traversals);
            }
            traversals.put(buffer, new WeakReference<>(traversal));
        }
        return traversal;
    }

    /**
     * Tests whether a direct style call is retaining the traversal on this buffer.
     *
     * @param buffer the output buffer.
     * @param traversal the traversal to check.
     * @return whether the direct output is still open.
     */
    static boolean isDirectTraversal(final StringBuffer buffer, final Traversal traversal) {
        final Map<StringBuffer, Traversal> direct = DIRECT_TRAVERSALS.get();
        return direct != null && direct.get(buffer) == traversal;
    }

    /**
     * Tests whether the value's type is excluded from cycle detection.
     *
     * @param value the value to test.
     * @return {@code true} for a {@link Number}, {@link Boolean}, or {@link Character}.
     */
    static boolean isExcludedFromCycleDetection(final Object value) {
        return value instanceof Number || value instanceof Boolean || value instanceof Character;
    }

    /**
     * Tests whether the registry contains the given object. Used by the reflection methods to avoid infinite loops.
     *
     * @param value The object to lookup in the registry.
     * @return boolean {@code true} if the registry contains the given object.
     */
    static boolean isRegistered(final Object value) {
        return getRegistry().containsKey(value);
    }

    /**
     * Registers the given object. Used by the reflection methods to avoid infinite loops.
     *
     * @param value The object to register.
     */
    static void register(final Object value) {
        if (value != null) {
            getRegistry().put(value, null);
        }
    }

    /**
     * Registers a style's root, including when a custom style defers the class name or identity hash code until after {@link #appendStart}.
     *
     * @param buffer the output buffer.
     * @param object the object being formatted.
     */
    private static void register(final StringBuffer buffer, final Object object) {
        final RootRegistry roots = ROOTS.get();
        if (roots != null) {
            roots.registerOutput(buffer, object);
        }
        register(object);
    }

    /**
     * Releases an unfinished output whether its registration is tracked by buffer or by root.
     *
     * @param buffer the output buffer.
     * @param root the object being formatted.
     * @param registration the output's registration, or {@code null} for a null root or an output tracked by buffer.
     */
    static void releaseOutput(final StringBuffer buffer, final Object root, final RootRegistration registration) {
        if (registration == null) {
            closeOutput(buffer, root);
        } else {
            releaseRoot(root, registration);
        }
    }

    /**
     * Releases this output's share of the registration, preserving the work of callbacks on the same root.
     *
     * @param root the object being formatted.
     * @param registration the output's registration.
     */
    static void releaseRoot(final Object root, final RootRegistration registration) {
        final RootRegistry roots = ROOTS.get();
        if (registration != null && roots != null && registration == roots.get(root) && --registration.count == 0) {
            unregister(root);
        }
    }

    /**
     * Removes collected weak identity keys from a traversal or root registry.
     *
     * @param collected the reference queue to drain.
     * @param keys the keys associated with that queue.
     */
    private static void removeCollected(final ReferenceQueue<Object> collected, final Set<VisitedReference> keys) {
        Reference<?> reference;
        while ((reference = collected.poll()) != null) {
            keys.remove(reference);
        }
    }

    /**
     * Restores a registration removed by this builder's style before it threw.
     *
     * @param root the object being formatted.
     * @param registration the registration at the start of completion.
     */
    static void restoreRoot(final Object root, final RootRegistration registration) {
        if (registration != null && registration.completing == null && !isRegistered(root)) {
            roots().put(root, registration);
            register(root);
        }
    }

    /**
     * Retains a direct style's traversal between calls on the same buffer.
     *
     * @param buffer the output buffer.
     * @param traversal the traversal to retain.
     */
    static void retainTraversal(final StringBuffer buffer, final Traversal traversal) {
        Map<StringBuffer, Traversal> direct = DIRECT_TRAVERSALS.get();
        if (direct == null) {
            direct = new WeakHashMap<>();
            DIRECT_TRAVERSALS.set(direct);
        }
        direct.put(buffer, traversal);
    }

    /**
     * Gets or creates the current thread's root registry.
     *
     * @return the root registry.
     */
    private static RootRegistry roots() {
        RootRegistry roots = ROOTS.get();
        if (roots == null) {
            roots = new RootRegistry();
            ROOTS.set(roots);
        }
        return roots;
    }

    /**
     * Saves visits before construction invokes the style and configuration setters.
     *
     * <p>
     * A nested builder shares the active traversal, but the supplied buffer may already have a traversal of its own.
     * A failed append or completion in a setter can clear the buffer's visits and remove its direct style association.
     * </p>
     *
     * @param buffer the supplied buffer, or {@code null} for a new buffer.
     * @return an action to restore the borrowed state on failure, or {@code null} for a new traversal.
     */
    static Runnable saveTraversal(final StringBuffer buffer) {
        final Traversal active = getActiveTraversal();
        final Traversal existing = buffer == null ? null : findTraversal(buffer);
        if (active == null && existing == null) {
            return null;
        }
        final Traversal previous = active == null ? null : active.copyIfVisited();
        final Traversal separate = existing == active ? null : existing;
        final Traversal saved = separate == null ? null : separate.copyIfVisited();
        final boolean retained = separate != null && isDirectTraversal(buffer, separate);
        return () -> {
            if (active != null) {
                active.restore(previous);
            }
            if (separate != null && (!retained || isDirectTraversal(buffer, separate))) {
                separate.restore(saved);
            }
        };
    }

    /**
     * Starts a direct recursive-style traversal unless a builder or style is already rendering.
     *
     * @param buffer the output buffer.
     * @return whether the caller owns the traversal and must end it.
     */
    static boolean startStyleTraversal(final StringBuffer buffer) {
        return startTraversal(getTraversal(buffer));
    }

    /**
     * Starts a traversal, sharing the active traversal when called by a nested builder.
     *
     * @param traversal the output buffer's traversal state.
     * @return whether the caller owns the traversal and must end it.
     */
    static boolean startTraversal(final Traversal traversal) {
        final Traversal active = TRAVERSAL_ACTIVE.get();
        if (active != null) {
            if (active != traversal) {
                active.addAll(traversal);
            }
            return false;
        }
        TRAVERSAL_ACTIVE.set(traversal);
        return true;
    }

    /**
     * Unregisters the given object.
     *
     * <p>
     * Used by the reflection methods to avoid infinite loops.
     * </p>
     *
     * @param value The object to unregister.
     * @return the removed builder registration, or {@code null}.
     */
    static RootRegistration unregister(final Object value) {
        return unregister(null, value);
    }

    /**
     * Ends the registration for an output buffer, preserving any other output sharing a direct style call's root.
     *
     * @param buffer the completing output buffer, or {@code null} to remove the entire registration.
     * @param value the object to unregister.
     * @return the removed builder registration, or {@code null}.
     */
    private static RootRegistration unregister(final StringBuffer buffer, final Object value) {
        if (value == null) {
            return null;
        }
        final RootRegistry roots = ROOTS.get();
        if (buffer != null && roots != null && roots.releaseOutput(buffer, value, false)) {
            return null;
        }
        final RootRegistration registration = roots == null ? null : roots.remove(value);
        final Map<Object, Object> registry = getRegistry();
        registry.remove(value);
        if (registry.isEmpty()) {
            REGISTRY.remove();
        }
        return registration;
    }

    /**
     * Whether to use the field names, the default is {@code true}.
     */
    private boolean useFieldNames = true;

    /**
     * Whether to use the class name, the default is {@code true}.
     */
    private boolean useClassName = true;

    /**
     * Whether to use short class names, the default is {@code false}.
     */
    private boolean useShortClassName;

    /**
     * Whether to use the identity hash code, the default is {@code true}.
     */
    private boolean useIdentityHashCode = true;

    /**
     * The content start {@code '['}.
     */
    private String contentStart = "[";

    /**
     * The content end {@code ']'}.
     */
    private String contentEnd = "]";

    /**
     * The field name value separator {@code '='}.
     */
    private String fieldNameValueSeparator = "=";

    /**
     * Whether the field separator should be added before any other fields.
     */
    private boolean fieldSeparatorAtStart;

    /**
     * Whether the field separator should be added after any other fields.
     */
    private boolean fieldSeparatorAtEnd;

    /**
     * The field separator {@code ','}.
     */
    private String fieldSeparator = ",";

    /**
     * The array start <code>'{'</code>.
     */
    private String arrayStart = "{";

    /**
     * The array separator {@code ','}.
     */
    private String arraySeparator = ",";

    /**
     * The detail for array content.
     */
    private boolean arrayContentDetail = true;

    /**
     * The array end {@code '}'}.
     */
    private String arrayEnd = "}";

    /**
     * The value to use when fullDetail is {@code null}, the default value is {@code true}.
     */
    private boolean defaultFullDetail = true;

    /**
     * The {@code null} text {@code "<null>"}.
     */
    private String nullText = "<null>";

    /**
     * The summary size text start {@code "<size="}.
     */
    private String sizeStartText = "<size=";

    /**
     * The summary size text start {@code ">"}.
     */
    private String sizeEndText = ">";

    /**
     * The summary object text start {@code "<"}.
     */
    private String summaryObjectStartText = "<";

    /**
     * The summary object text start {@code ">"}.
     */
    private String summaryObjectEndText = ">";

    /**
     * Constructs a new instance.
     */
    protected ToStringStyle() {
    }

    /**
     * Appends to the {@code toString} a {@code boolean} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final boolean value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} a {@code boolean} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the toString.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final boolean[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} a {@code byte} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final byte value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} a {@code byte} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the {@code toString}.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final byte[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} a {@code char} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final char value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} a {@code char} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the {@code toString}.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final char[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} a {@code double} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final double value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} a {@code double} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the toString.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final double[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} a {@code float} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final float value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} a {@code float} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the toString.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final float[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} an {@code int} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final int value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} an {@code int} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the {@code toString}.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final int[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} a {@code long} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final long value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} a {@code long} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the {@code toString}.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final long[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} an {@link Object} value, printing the full {@code toString} of the {@link Object} passed in.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param value      The value to add to the {@code toString}.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final Object value, final Boolean fullDetail) {
        appendFieldStart(buffer, fieldName, fullDetail);
        appendFieldValue(buffer, fieldName, value, fullDetail);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} an {@link Object} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the toString.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final Object[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendArrayDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends to the {@code toString} a {@code short} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     * @param value     The value to add to the {@code toString}.
     */
    public void append(final StringBuffer buffer, final String fieldName, final short value) {
        appendFieldStart(buffer, fieldName);
        appendDetail(buffer, fieldName, value);
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends to the {@code toString} a {@code short} array.
     *
     * @param buffer     The {@link StringBuffer} to populate.
     * @param fieldName  The field name.
     * @param array      The array to add to the {@code toString}.
     * @param fullDetail {@code true} for detail, {@code false} for summary info, {@code null} for style decides.
     */
    public void append(final StringBuffer buffer, final String fieldName, final short[] array, final Boolean fullDetail) {
        appendArray(buffer, fieldName, array, fullDetail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
    }

    /**
     * Appends an array field using the formatting methods for its declared array type.
     *
     * @param <T> the array type.
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param array the array to append, possibly {@code null}.
     * @param fullDetail whether to show full detail, or {@code null} to use the style's default.
     * @param detail the detail method for this array type.
     * @param summary the summary method for this array type.
     */
    private <T> void appendArray(final StringBuffer buffer, final String fieldName, final T array, final Boolean fullDetail,
            final ArrayAppender<T> detail, final ArrayAppender<T> summary) {
        appendFieldStart(buffer, fieldName, fullDetail);
        if (array == null) {
            appendNullText(buffer, fieldName);
        } else {
            appendArrayValue(buffer, fieldName, array, isFullDetail(fullDetail), detail, summary);
        }
        appendFieldEnd(buffer, fieldName);
    }

    /**
     * Appends the delimiter before the next primitive array element or closes the array after the last one.
     * An empty array needs both delimiters on the first call.
     *
     * @param buffer the buffer to populate.
     * @param index the next element index, starting at zero.
     * @param length the array length.
     * @return whether to append the element at this index.
     */
    private boolean appendArrayDelimiter(final StringBuffer buffer, final int index, final int length) {
        if (index == 0) {
            buffer.append(getArrayStart());
        }
        if (index == length) {
            buffer.append(getArrayEnd());
            return false;
        }
        appendArraySeparator(buffer, index);
        return true;
    }

    /**
     * Appends an explicitly supplied object array using the style's detail method.
     *
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param array the array to append.
     */
    private void appendArrayDetail(final StringBuffer buffer, final String fieldName, final Object[] array) {
        appendArrayDetail(buffer, fieldName, array, ToStringStyle::appendDetail);
    }

    /**
     * Formats an object array once along the current path, allowing repeated references on separate branches.
     *
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param array the array to append.
     * @param detail the array formatter.
     */
    private void appendArrayDetail(final StringBuffer buffer, final String fieldName, final Object[] array, final ArrayAppender<Object[]> detail) {
        final Object[] path = ARRAY_GUARD.path();
        final int level = ARRAY_GUARD.enter(path, array);
        if (level == CycleGuard.CYCLE) {
            appendCyclicObject(buffer, fieldName, array);
            return;
        }
        try {
            detail.append(this, buffer, fieldName, array);
        } finally {
            ARRAY_GUARD.exit(path, level, array);
        }
    }

    /**
     * Appends each object array element through the style's indexed detail method.
     *
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param array the array to append.
     */
    private void appendArrayElements(final StringBuffer buffer, final String fieldName, final Object[] array) {
        buffer.append(getArrayStart());
        for (int i = 0; i < array.length; i++) {
            appendDetail(buffer, fieldName, i, array[i]);
        }
        buffer.append(getArrayEnd());
    }

    /**
     * Appends the array separator before each element after the first.
     *
     * @param buffer the buffer to populate.
     * @param index the zero-based index of the element.
     */
    private void appendArraySeparator(final StringBuffer buffer, final int index) {
        if (index > 0) {
            buffer.append(getArraySeparator());
        }
    }

    /**
     * Appends a non-null array at the resolved detail level without adding field delimiters.
     *
     * @param <T> the array type.
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param array the array to append.
     * @param fullDetail whether to show full detail.
     * @param detail the detail method for this array type.
     * @param summary the summary method for this array type.
     */
    private <T> void appendArrayValue(final StringBuffer buffer, final String fieldName, final T array, final boolean fullDetail,
            final ArrayAppender<T> detail, final ArrayAppender<T> summary) {
        (fullDetail ? detail : summary).append(this, buffer, fieldName, array);
    }

    /**
     * Appends to the {@code toString} the class name.
     *
     * @param buffer The {@link StringBuffer} to populate.
     * @param object The {@link Object} whose name to output.
     */
    protected void appendClassName(final StringBuffer buffer, final Object object) {
        if (isUseClassName() && object != null) {
            register(buffer, object);
            if (isUseShortClassName()) {
                buffer.append(getShortClassName(object.getClass()));
            } else {
                buffer.append(object.getClass().getName());
            }
        }
    }

    /**
     * Appends to the {@code toString} the content end.
     *
     * @param buffer The {@link StringBuffer} to populate.
     */
    protected void appendContentEnd(final StringBuffer buffer) {
        buffer.append(getContentEnd());
    }

    /**
     * Appends to the {@code toString} the content start.
     *
     * @param buffer The {@link StringBuffer} to populate.
     */
    protected void appendContentStart(final StringBuffer buffer) {
        buffer.append(getContentStart());
    }

    /**
     * Appends to the {@code toString} an {@link Object} value that has been detected to participate in a cycle. This implementation will print the standard
     * string value of the value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended
     * @param value     The value to add to the {@code toString}, not {@code null}.
     * @since 2.2
     */
    protected void appendCyclicObject(final StringBuffer buffer, final String fieldName, final Object value) {
        ObjectUtils.identityToString(buffer, value);
    }

    /**
     * Appends to the {@code toString} a {@code boolean} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final boolean value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of a {@code boolean} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final boolean[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} a {@code byte} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final byte value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of a {@code byte} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final byte[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} a {@code char} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final char value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of a {@code char} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final char[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} a {@link Collection}.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param coll      The {@link Collection} to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final Collection<?> coll) {
        buffer.append('['); // backward compatibility
        boolean first = true;
        for (final Object item : coll) {
            if (!first) {
                buffer.append(", "); // backward compatibility
            }
            first = false;
            if (item == null) {
                appendNullText(buffer, fieldName);
            } else {
                appendInternal(buffer, fieldName, item, true);
            }
        }
        buffer.append(']'); // backward compatibility
    }

    /**
     * Appends to the {@code toString} a {@code double} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final double value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of a {@code double} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final double[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} a {@code float} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final float value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of a {@code float} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final float[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} an {@code int} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final int value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of an {@link Object} array item.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param i         The array item index to add.
     * @param item      The array item to add.
     * @since 3.11
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final int i, final Object item) {
        appendArraySeparator(buffer, i);
        if (item == null) {
            appendNullText(buffer, fieldName);
        } else {
            appendInternal(buffer, fieldName, item, isArrayContentDetail());
        }
    }

    /**
     * Appends to the {@code toString} the detail of an {@code int} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final int[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} a {@code long} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final long value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of a {@code long} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final long[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} a {@link Map}.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param map       The {@link Map} to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final Map<?, ?> map) {
        buffer.append('{'); // backward compatibility
        boolean first = true;
        for (final Map.Entry<?, ?> item : map.entrySet()) {
            if (!first) {
                buffer.append(getArraySeparator());
                buffer.append(' '); // backward compatibility
            }
            first = false;
            if (item == null) {
                appendNullText(buffer, fieldName);
            } else {
                appendInternal(buffer, fieldName, item.getKey(), true);
                buffer.append(getFieldNameValueSeparator());
                appendInternal(buffer, fieldName, item.getValue(), true);
            }
        }
        buffer.append('}'); // backward compatibility
    }

    /**
     * Appends to the {@code toString} an {@link Object} value, printing the full detail of the {@link Object}.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final Object value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of an {@link Object} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final Object[] array) {
        appendObjectArray(buffer, fieldName, array);
    }

    /**
     * Appends to the {@code toString} a {@code short} value.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final short value) {
        buffer.append(value);
    }

    /**
     * Appends to the {@code toString} the detail of a {@code short} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final short[] array) {
        for (int i = 0; appendArrayDelimiter(buffer, i, array.length); i++) {
            appendDetail(buffer, fieldName, array[i]);
        }
    }

    /**
     * Appends to the {@code toString} the end of data indicator.
     *
     * <p>
     * Completing an output buffer releases its traversal state unless it is still shared by an active enclosing traversal.
     * </p>
     *
     * @param buffer The {@link StringBuffer} to populate.
     * @param object The {@link Object} to build a {@code toString} for.
     */
    public void appendEnd(final StringBuffer buffer, final Object object) {
        try {
            if (!isFieldSeparatorAtEnd()) {
                removeLastFieldSeparator(buffer);
            }
            appendContentEnd(buffer);
        } finally {
            final RootRegistration registration = unregister(buffer, object);
            if (registration != null && registration.completing == buffer) {
                // Only this buffer's builder can restore the registration if an override throws after calling super.appendEnd().
                registration.completing = null;
            }
            final Traversal traversal = findTraversal(buffer);
            if (traversal != null) {
                clearTraversal(buffer, traversal);
            }
        }
    }

    /**
     * Appends to the {@code toString} the field end.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     */
    protected void appendFieldEnd(final StringBuffer buffer, final String fieldName) {
        appendFieldSeparator(buffer);
    }

    /**
     * Appends to the {@code toString} the field separator.
     *
     * @param buffer The {@link StringBuffer} to populate.
     */
    protected void appendFieldSeparator(final StringBuffer buffer) {
        buffer.append(getFieldSeparator());
    }

    /**
     * Restores a missing field separator without duplicating the separator already present in the copied text.
     *
     * @param buffer the buffer to populate.
     * @param length the number of characters available for the separator.
     */
    private void appendFieldSeparatorIfMissing(final StringBuffer buffer, final int length) {
        final String separator = getFieldSeparator();
        if (StringUtils.isNotEmpty(separator) && separator.length() <= length && Strings.CS.endsWith(buffer, separator)) {
            return;
        }
        final int end = buffer.length();
        // Wrapping may replace the separator's trailing spaces with a line break and indentation.
        int whitespaceStart = end;
        while (whitespaceStart > end - length && Character.isWhitespace(buffer.charAt(whitespaceStart - 1))) {
            whitespaceStart--;
        }
        if (whitespaceStart < end && StringUtils.containsAny(buffer.substring(whitespaceStart), '\r', '\n')) {
            final String prefix = StringUtils.stripEnd(separator, null);
            final int position = whitespaceStart - prefix.length();
            if (position >= end - length && prefix.equals(buffer.substring(position, whitespaceStart)) && hasCustomFieldSeparator()) {
                return;
            }
        }
        // An override may write a different separator. Compare only with the current fields.
        appendFieldSeparator(buffer);
        final int written = buffer.length() - end;
        if (written > 0 && written <= length && buffer.substring(end).equals(buffer.substring(end - written, end))) {
            buffer.setLength(end);
        }
    }

    /**
     * Appends to the {@code toString} the field start.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name.
     */
    protected void appendFieldStart(final StringBuffer buffer, final String fieldName) {
        if (isUseFieldNames() && fieldName != null) {
            buffer.append(fieldName);
            buffer.append(getFieldNameValueSeparator());
        }
    }

    /**
     * Starts an object or array field, allowing styles to validate the detail request before writing to the buffer.
     *
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param fullDetail whether to show full detail, or {@code null} to use the style's default.
     */
    void appendFieldStart(final StringBuffer buffer, final String fieldName, final Boolean fullDetail) {
        appendFieldStart(buffer, fieldName);
    }

    /**
     * Appends a field value without the field name or separator.
     *
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param value the value to append, possibly {@code null}.
     * @param fullDetail whether to show full detail, or {@code null} to use the style's default.
     */
    private void appendFieldValue(final StringBuffer buffer, final String fieldName, final Object value, final Boolean fullDetail) {
        if (value == null) {
            appendNullText(buffer, fieldName);
        } else {
            appendInternal(buffer, fieldName, value, isFullDetail(fullDetail));
        }
    }

    /**
     * Appends the {@link System#identityHashCode(java.lang.Object)}.
     *
     * @param buffer The {@link StringBuffer} to populate.
     * @param object The {@link Object} whose id to output.
     */
    protected void appendIdentityHashCode(final StringBuffer buffer, final Object object) {
        if (isUseIdentityHashCode() && object != null) {
            register(buffer, object);
            buffer.append('@');
            buffer.append(ObjectUtils.identityHashCodeHex(object));
        }
    }

    /**
     * Appends to the {@code toString} an {@link Object}, correctly interpreting its type.
     *
     * <p>
     * This method performs the main lookup by Class type to correctly route arrays, {@link Collection}s, {@link Map}s and {@link Objects} to the appropriate
     * method.
     * </p>
     *
     * <p>
     * Either detail or summary views can be specified.
     * </p>
     *
     * <p>
     * If a cycle is detected, an object will be appended with the {@code Object.toString()} format.
     * </p>
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}, not {@code null}.
     * @param detail    output detail or not.
     */
    protected void appendInternal(final StringBuffer buffer, final String fieldName, final Object value, final boolean detail) {
        final boolean registered = isRegistered(value);
        if (!registered) {
            register(value);
        } else if (!isExcludedFromCycleDetection(value)) {
            appendCyclicObject(buffer, fieldName, value);
            return;
        }
        try {
            if (value instanceof Collection<?>) {
                if (detail) {
                    appendDetail(buffer, fieldName, (Collection<?>) value);
                } else {
                    appendSummarySize(buffer, fieldName, ((Collection<?>) value).size());
                }
            } else if (value instanceof Map<?, ?>) {
                if (detail) {
                    appendDetail(buffer, fieldName, (Map<?, ?>) value);
                } else {
                    appendSummarySize(buffer, fieldName, ((Map<?, ?>) value).size());
                }
            } else if (value instanceof long[]) {
                appendArrayValue(buffer, fieldName, (long[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (value instanceof int[]) {
                appendArrayValue(buffer, fieldName, (int[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (value instanceof short[]) {
                appendArrayValue(buffer, fieldName, (short[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (value instanceof byte[]) {
                appendArrayValue(buffer, fieldName, (byte[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (value instanceof char[]) {
                appendArrayValue(buffer, fieldName, (char[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (value instanceof double[]) {
                appendArrayValue(buffer, fieldName, (double[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (value instanceof float[]) {
                appendArrayValue(buffer, fieldName, (float[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (value instanceof boolean[]) {
                appendArrayValue(buffer, fieldName, (boolean[]) value, detail, ToStringStyle::appendDetail, ToStringStyle::appendSummary);
            } else if (ObjectUtils.isArray(value)) {
                appendArrayValue(buffer, fieldName, (Object[]) value, detail, ToStringStyle::appendArrayDetail, ToStringStyle::appendSummary);
            } else if (detail) {
                appendDetail(buffer, fieldName, value);
            } else {
                appendSummary(buffer, fieldName, value);
            }
        } finally {
            if (!registered) {
                unregister(value);
            }
        }
    }

    /**
     * Appends to the {@code toString} an indicator for {@code null}.
     *
     * <p>
     * The default indicator is {@code "<null>"}.
     * </p>
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     */
    protected void appendNullText(final StringBuffer buffer, final String fieldName) {
        buffer.append(getNullText());
    }

    /**
     * Shares the element loop between the two array detail methods. An explicit append already guards the array before calling the style's override.
     *
     * @param buffer the buffer to populate.
     * @param fieldName the field name.
     * @param array the array to append.
     */
    private void appendObjectArray(final StringBuffer buffer, final String fieldName, final Object[] array) {
        if (ARRAY_GUARD.contains(array)) {
            appendArrayElements(buffer, fieldName, array);
        } else {
            appendArrayDetail(buffer, fieldName, array, ToStringStyle::appendArrayElements);
        }
    }

    /**
     * Checks for a cycle before invoking the reflection hook. The hook can delegate to an explicit append, so the formatter that visits the elements
     * enters the array.
     *
     * @param buffer the buffer to populate.
     * @param array the array to append.
     */
    final void appendReflectedArray(final StringBuffer buffer, final Object array) {
        if (array instanceof Object[] && ARRAY_GUARD.contains(array)) {
            appendCyclicObject(buffer, null, array);
        } else {
            reflectionAppendArrayDetail(buffer, null, array);
        }
    }

    /**
     * Appends a reflected root array before any other content. By default, the array goes inside the usual object delimiters.
     *
     * @param buffer the buffer to populate.
     * @param array the root array to append.
     * @return whether the style wrote the complete root value and the builder should skip {@link #appendEnd(StringBuffer, Object)}.
     */
    boolean appendRootArray(final StringBuffer buffer, final Object array) {
        appendReflectedArray(buffer, array);
        return false;
    }

    /**
     * Appends to the {@code toString} the start of data indicator.
     *
     * <p>
     * Direct calls open traversal state for this buffer. Complete the output with {@link #appendEnd(StringBuffer, Object)} or the owning builder's
     * {@link ToStringBuilder#toString()} to release that state.
     * </p>
     *
     * <p>
     * If a start callback throws, this method releases the registration and traversal state it acquired. Any text already appended remains in the buffer.
     * </p>
     *
     * @param buffer The {@link StringBuffer} to populate.
     * @param object The {@link Object} to build a {@code toString} for.
     */
    public void appendStart(final StringBuffer buffer, final Object object) {
        final Traversal active = TRAVERSAL_ACTIVE.get();
        final Traversal traversal = active == null ? getTraversal(buffer) : active;
        if (object != null) {
            final RootRegistry roots = roots();
            final boolean sameOutput = roots.isStarting(buffer, object);
            if (sameOutput && roots.startingStyle == this) {
                roots.startingStyle = null;
                appendStartDetails(buffer, object);
                return;
            }
            appendStartDirect(buffer, object, traversal, sameOutput ? roots : null);
            if (sameOutput) {
                // The enclosing call retains the traversal only if all its callbacks succeed.
                return;
            }
        }
        // The local reference keeps the traversal alive during startup. Retain it between calls only after success.
        if (active == null) {
            retainTraversal(buffer, traversal);
        }
    }

    /**
     * Writes the opening elements for a non-null root.
     *
     * @param buffer the output buffer.
     * @param object the object being formatted.
     */
    private void appendStartDetails(final StringBuffer buffer, final Object object) {
        appendClassName(buffer, object);
        appendIdentityHashCode(buffer, object);
        appendContentStart(buffer);
        if (isFieldSeparatorAtStart()) {
            appendFieldSeparator(buffer);
        }
    }

    /**
     * Starts a direct output and restores the enclosing output's state if a callback fails.
     *
     * @param buffer the output buffer.
     * @param object the object being formatted.
     * @param traversal the traversal shared by the callbacks.
     * @param enclosing the enclosing start on this buffer and root, or {@code null} for a separate output.
     */
    private void appendStartDirect(final StringBuffer buffer, final Object object, final Traversal traversal, final RootRegistry enclosing) {
        final Traversal previous = traversal.copyIfVisited();
        final boolean delegated = enclosing != null && enclosing.starting != null;
        final RootRegistration registered = delegated ? getRootRegistration(object) : null;
        boolean started = false;
        try {
            if (delegated) {
                appendStartDetails(buffer, object);
            } else {
                start(null, buffer, object, false);
            }
            started = true;
        } finally {
            if (!started) {
                if (delegated && enclosing.starting != registered) {
                    releaseRoot(object, enclosing.starting);
                }
                traversal.restore(previous);
            }
        }
    }

    /**
     * Appends to the {@code toString} a summary of a {@code boolean} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final boolean[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a summary of a {@code byte} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final byte[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a summary of a {@code char} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final char[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a summary of a {@code double} array.
     *
     * @param buffer    The {@link StringBuffer} to populate
     * @param fieldName The field name, typically not used as already appended
     * @param array     The array to add to the {@code toString}, not {@code null}
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final double[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a summary of a {@code float} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final float[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a summary of an {@code int} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final int[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a summary of a {@code long} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final long[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} an {@link Object} value, printing a summary of the {@link Object}.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param value     The value to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final Object value) {
        buffer.append(getSummaryObjectStartText());
        buffer.append(getShortClassName(value.getClass()));
        buffer.append(getSummaryObjectEndText());
    }

    /**
     * Appends to the {@code toString} a summary of an {@link Object} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final Object[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a summary of a {@code short} array.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     */
    protected void appendSummary(final StringBuffer buffer, final String fieldName, final short[] array) {
        appendSummarySize(buffer, fieldName, array.length);
    }

    /**
     * Appends to the {@code toString} a size summary.
     *
     * <p>
     * The size summary is used to summarize the contents of {@link Collection}s, {@link Map}s and arrays.
     * </p>
     *
     * <p>
     * The output consists of a prefix, the passed in size and a suffix.
     * </p>
     *
     * <p>
     * The default format is {@code "<size=n>"}.
     * </p>
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param size      The size to append.
     */
    protected void appendSummarySize(final StringBuffer buffer, final String fieldName, final int size) {
        buffer.append(getSizeStartText());
        buffer.append(size);
        buffer.append(getSizeEndText());
    }

    /**
     * Appends to the {@code toString} the superclass toString.
     * <p>
     * NOTE: It assumes that the toString has been created from the same ToStringStyle.
     * </p>
     *
     * <p>
     * A {@code null} {@code superToString} is ignored.
     * </p>
     *
     * @param buffer        The {@link StringBuffer} to populate.
     * @param superToString The {@code super.toString()}.
     * @since 2.0
     */
    public void appendSuper(final StringBuffer buffer, final String superToString) {
        appendToString(buffer, superToString);
    }

    /**
     * Appends to the {@code toString} another toString.
     * <p>
     * NOTE: It assumes that the toString has been created from the same ToStringStyle.
     * </p>
     *
     * <p>
     * A {@code null} {@code toString} is ignored.
     * </p>
     *
     * @param buffer   The {@link StringBuffer} to populate.
     * @param toString The additional {@code toString}.
     * @since 2.0
     */
    public void appendToString(final StringBuffer buffer, final String toString) {
        if (toString == null) {
            return;
        }
        final String opening = getContentStart();
        final int end = toString.lastIndexOf(getContentEnd());
        int start = getContentStartIndex(toString, opening, end) + opening.length();
        if (start < 0 || start >= end) {
            return;
        }
        final boolean atStart = isFieldSeparatorAtStart();
        final boolean atEnd = isFieldSeparatorAtEnd();
        if (atStart && !atEnd) {
            removeLastFieldSeparator(buffer);
        } else if (atStart && buffer.length() > 0) {
            // The style may write a different separator at the beginning of an object than between fields.
            final String separator = getLeadingFieldSeparator(toString, start);
            if (separator.length() <= end - start && toString.startsWith(separator, start)) {
                start += separator.length();
                if (start == end) {
                    return;
                }
                if (!Strings.CS.endsWith(buffer, separator)) {
                    appendFieldSeparatorIfMissing(buffer, buffer.length());
                }
            }
        }
        buffer.append(toString, start, end);
        if (atEnd) {
            appendFieldSeparatorIfMissing(buffer, end - start);
        } else {
            appendFieldSeparator(buffer);
        }
    }

    /**
     * Gets the array end text.
     *
     * @return The current array end text.
     */
    protected String getArrayEnd() {
        return arrayEnd;
    }

    /**
     * Gets the array separator text.
     *
     * @return The current array separator text.
     */
    protected String getArraySeparator() {
        return arraySeparator;
    }

    /**
     * Gets the array start text.
     *
     * @return The current array start text.
     */
    protected String getArrayStart() {
        return arrayStart;
    }

    /**
     * Gets the content end text.
     *
     * @return The current content end text.
     */
    protected String getContentEnd() {
        return contentEnd;
    }

    /**
     * Gets the content start text.
     *
     * @return The current content start text.
     */
    protected String getContentStart() {
        return contentStart;
    }

    /**
     * Finds the opening delimiter, skipping brackets in an array class name.
     *
     * @param source the formatted object.
     * @param opening the opening delimiter.
     * @param end the index of the closing delimiter.
     * @return the delimiter index, or -1 if it is absent.
     */
    private int getContentStartIndex(final String source, final String opening, final int end) {
        final int first = source.indexOf(opening);
        if (first < 0 || !(opening.startsWith("[") || opening.startsWith("]")) || !isUseClassName()) {
            return first;
        }
        final int bracket = source.indexOf('[');
        if (bracket < 0 || bracket > first) {
            return first;
        }
        final boolean identity = isUseIdentityHashCode();
        // Brackets after the identity hash code belong to the content, even when the value looks like another array prefix.
        if (identity && getIdentityHashCodeEnd(source, source.lastIndexOf('@', bracket)) == bracket) {
            return first;
        }
        final boolean shortName = isUseShortClassName();
        // A full array name starts with a bracket. A bracket following a class identifier starts the content.
        if (!identity && !shortName && bracket > 0 && Character.isJavaIdentifierPart(source.codePointBefore(bracket))) {
            return first;
        }
        // Each dimension adds [] to a short name (int[][]) or [ to a full name ([[I).
        final String dimension = shortName ? "[]" : "[";
        int nameEnd = bracket;
        while (source.startsWith(dimension, nameEnd)) {
            nameEnd += dimension.length();
        }
        if (!shortName) {
            // Skip the primitive type code or the reference type name.
            if (source.startsWith("L", nameEnd)) {
                nameEnd = source.indexOf(';', nameEnd) + 1;
            } else if (nameEnd < source.length() && "BCDFIJSZ".indexOf(source.charAt(nameEnd)) >= 0) {
                nameEnd++;
            } else {
                return first;
            }
        } else if (!identity) {
            // The last [] may enclose empty content. Keep the opening delimiter entirely before the closing delimiter.
            return nameEnd > first ? source.lastIndexOf(opening, Math.min(nameEnd, end - opening.length())) : first;
        }
        final int index = identity ? getIdentityHashCodeEnd(source, nameEnd) : nameEnd;
        return index > first && source.startsWith(opening, index) ? index : first;
    }

    /**
     * Gets the field name value separator text.
     *
     * @return The current field name value separator text.
     */
    protected String getFieldNameValueSeparator() {
        return fieldNameValueSeparator;
    }

    /**
     * Gets the field separator text.
     *
     * @return The current field separator text.
     */
    protected String getFieldSeparator() {
        return fieldSeparator;
    }

    /**
     * Gets the separator at the start of the supplied object's fields.
     *
     * @param source the formatted object.
     * @param start the start of its content.
     * @return the custom separator if it matches, otherwise the configured separator.
     */
    private String getLeadingFieldSeparator(final String source, final int start) {
        final StringBuffer prefix = new StringBuffer().append(source, 0, start);
        appendFieldSeparator(prefix);
        final String separator = prefix.substring(start);
        return source.startsWith(separator, start) ? separator : getFieldSeparator();
    }

    /**
     * Gets the text to output when {@code null} found.
     *
     * @return The current text to output when null found.
     */
    protected String getNullText() {
        return nullText;
    }

    /**
     * Gets the short class name for a class.
     *
     * <p>
     * The short class name is the class name excluding the package name.
     * </p>
     *
     * @param cls The {@link Class} to get the short name of.
     * @return The short name.
     */
    protected String getShortClassName(final Class<?> cls) {
        return ClassUtils.getShortClassName(cls);
    }

    /**
     * Gets the end text to output when a {@link Collection}, {@link Map} or array size is output.
     *
     * <p>
     * This is output after the size value.
     * </p>
     *
     * @return The current end of size text.
     */
    protected String getSizeEndText() {
        return sizeEndText;
    }

    /**
     * Gets the start text to output when a {@link Collection}, {@link Map} or array size is output.
     *
     * <p>
     * This is output before the size value.
     * </p>
     *
     * @return The current start of size text.
     */
    protected String getSizeStartText() {
        return sizeStartText;
    }

    /**
     * Gets the end text to output when an {@link Object} is output in summary mode.
     *
     * <p>
     * This is output after the size value.
     * </p>
     *
     * @return The current end of summary text.
     */
    protected String getSummaryObjectEndText() {
        return summaryObjectEndText;
    }

    /**
     * Gets the start text to output when an {@link Object} is output in summary mode.
     *
     * <p>
     * This is output before the size value.
     * </p>
     *
     * @return The current start of summary text.
     */
    protected String getSummaryObjectStartText() {
        return summaryObjectStartText;
    }

    /**
     * Tests whether a style can wrap the field separator at a line break.
     *
     * @return whether the style overrides the separator appender or its methods cannot be inspected.
     */
    private boolean hasCustomFieldSeparator() {
        for (Class<?> type = getClass(); type != ToStringStyle.class; type = type.getSuperclass()) {
            try {
                type.getDeclaredMethod("appendFieldSeparator", StringBuffer.class);
                return true;
            } catch (final NoSuchMethodException ignored) {
                // Check the superclass for an inherited override.
            } catch (final LinkageError | SecurityException ignored) {
                // An unrelated method may reference an optional class. Preserve the formatted line break.
                return true;
            }
        }
        return false;
    }

    /**
     * Tests whether to output array content detail.
     *
     * @return The current array content detail setting.
     */
    protected boolean isArrayContentDetail() {
        return arrayContentDetail;
    }

    /**
     * Tests whether full detail is used when the caller does not specify a detail level.
     *
     * @return The current defaultFullDetail flag.
     */
    protected boolean isDefaultFullDetail() {
        return defaultFullDetail;
    }

    /**
     * Tests whether the field separator should be added at the end of each buffer.
     *
     * @return fieldSeparatorAtEnd flag.
     * @since 2.0
     */
    protected boolean isFieldSeparatorAtEnd() {
        return fieldSeparatorAtEnd;
    }

    /**
     * Tests whether the field separator should be added at the start of each buffer.
     *
     * @return The fieldSeparatorAtStart flag.
     * @since 2.0
     */
    protected boolean isFieldSeparatorAtStart() {
        return fieldSeparatorAtStart;
    }

    /**
     * Tests whether this field should be output in full detail.
     *
     * <p>
     * This method converts a detail request into a detail level. The calling code may request full detail ({@code true}), but a subclass might ignore that and
     * always return {@code false}. The calling code may pass in {@code null} indicating that it doesn't care about the detail level. In this case the default
     * detail level is used.
     * </p>
     *
     * @param fullDetailRequest The detail level requested.
     * @return whether full detail is to be shown.
     */
    protected boolean isFullDetail(final Boolean fullDetailRequest) {
        if (fullDetailRequest == null) {
            return isDefaultFullDetail();
        }
        return fullDetailRequest.booleanValue();
    }

    // Setters and getters for the customizable parts of the style
    // These methods are not expected to be overridden, except to make public
    // (They are not public so that immutable subclasses can be written)
    /**
     * Tests whether to use the class name.
     *
     * @return The current useClassName flag.
     */
    protected boolean isUseClassName() {
        return useClassName;
    }

    /**
     * Tests whether to use the field names passed in.
     *
     * @return The current useFieldNames flag.
     */
    protected boolean isUseFieldNames() {
        return useFieldNames;
    }

    /**
     * Tests whether to use the identity hash code.
     *
     * @return The current useIdentityHashCode flag.
     */
    protected boolean isUseIdentityHashCode() {
        return useIdentityHashCode;
    }

    /**
     * Tests whether short class names should be output.
     *
     * @return The current useShortClassName flag.
     * @since 2.0
     */
    protected boolean isUseShortClassName() {
        return useShortClassName;
    }

    /**
     * Appends to the {@code toString} the detail of an array type.
     *
     * @param buffer    The {@link StringBuffer} to populate.
     * @param fieldName The field name, typically not used as already appended.
     * @param array     The array to add to the {@code toString}, not {@code null}.
     * @since 2.0
     */
    protected void reflectionAppendArrayDetail(final StringBuffer buffer, final String fieldName, final Object array) {
        if (array instanceof Object[]) {
            appendObjectArray(buffer, fieldName, (Object[]) array);
            return;
        }
        buffer.append(getArrayStart());
        final int length = Array.getLength(array);
        for (int i = 0; i < length; i++) {
            appendDetail(buffer, fieldName, i, Array.get(array, i));
        }
        buffer.append(getArrayEnd());
    }

    /**
     * Remove the last field separator from the buffer.
     *
     * @param buffer The {@link StringBuffer} to populate.
     * @since 2.0
     */
    protected void removeLastFieldSeparator(final StringBuffer buffer) {
        if (Strings.CS.endsWith(buffer, getFieldSeparator())) {
            buffer.setLength(buffer.length() - getFieldSeparator().length());
        }
    }

    /**
     * Sets whether to output array content detail.
     *
     * @param arrayContentDetail The new arrayContentDetail flag.
     */
    protected void setArrayContentDetail(final boolean arrayContentDetail) {
        this.arrayContentDetail = arrayContentDetail;
    }

    /**
     * Sets the array end text.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param arrayEnd The new array end text.
     */
    protected void setArrayEnd(final String arrayEnd) {
        this.arrayEnd = ObjectUtils.toString(arrayEnd);
    }

    /**
     * Sets the array separator text.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param arraySeparator The new array separator text.
     */
    protected void setArraySeparator(final String arraySeparator) {
        this.arraySeparator = ObjectUtils.toString(arraySeparator);
    }

    /**
     * Sets the array start text.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param arrayStart The new array start text.
     */
    protected void setArrayStart(final String arrayStart) {
        this.arrayStart = ObjectUtils.toString(arrayStart);
    }

    /**
     * Sets the content end text.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param contentEnd The new content end text.
     */
    protected void setContentEnd(final String contentEnd) {
        this.contentEnd = ObjectUtils.toString(contentEnd);
    }

    /**
     * Sets the content start text.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param contentStart The new content start text.
     */
    protected void setContentStart(final String contentStart) {
        this.contentStart = ObjectUtils.toString(contentStart);
    }

    /**
     * Sets whether to use full detail when the caller doesn't specify.
     *
     * @param defaultFullDetail The new defaultFullDetail flag.
     */
    protected void setDefaultFullDetail(final boolean defaultFullDetail) {
        this.defaultFullDetail = defaultFullDetail;
    }

    /**
     * Sets the field name value separator text.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param fieldNameValueSeparator The new field name value separator text.
     */
    protected void setFieldNameValueSeparator(final String fieldNameValueSeparator) {
        this.fieldNameValueSeparator = ObjectUtils.toString(fieldNameValueSeparator);
    }

    /**
     * Sets the field separator text.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param fieldSeparator The new field separator text.
     */
    protected void setFieldSeparator(final String fieldSeparator) {
        this.fieldSeparator = ObjectUtils.toString(fieldSeparator);
    }

    /**
     * Sets whether the field separator should be added at the end of each buffer.
     *
     * @param fieldSeparatorAtEnd The fieldSeparatorAtEnd flag.
     * @since 2.0
     */
    protected void setFieldSeparatorAtEnd(final boolean fieldSeparatorAtEnd) {
        this.fieldSeparatorAtEnd = fieldSeparatorAtEnd;
    }

    /**
     * Sets whether the field separator should be added at the start of each buffer.
     *
     * @param fieldSeparatorAtStart The fieldSeparatorAtStart flag.
     * @since 2.0
     */
    protected void setFieldSeparatorAtStart(final boolean fieldSeparatorAtStart) {
        this.fieldSeparatorAtStart = fieldSeparatorAtStart;
    }

    /**
     * Sets the text to output when {@code null} found.
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param nullText The new text to output when null found.
     */
    protected void setNullText(final String nullText) {
        this.nullText = ObjectUtils.toString(nullText);
    }

    /**
     * Sets the end text to output when a {@link Collection}, {@link Map} or array size is output.
     *
     * <p>
     * This is output after the size value.
     * </p>
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param sizeEndText The new end of size text.
     */
    protected void setSizeEndText(final String sizeEndText) {
        this.sizeEndText = ObjectUtils.toString(sizeEndText);
    }

    /**
     * Sets the start text to output when a {@link Collection}, {@link Map} or array size is output.
     *
     * <p>
     * This is output before the size value.
     * </p>
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param sizeStartText The new start of size text.
     */
    protected void setSizeStartText(final String sizeStartText) {
        this.sizeStartText = ObjectUtils.toString(sizeStartText);
    }

    /**
     * Sets the end text to output when an {@link Object} is output in summary mode.
     *
     * <p>
     * This is output after the size value.
     * </p>
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param summaryObjectEndText The new end of summary text.
     */
    protected void setSummaryObjectEndText(final String summaryObjectEndText) {
        this.summaryObjectEndText = ObjectUtils.toString(summaryObjectEndText);
    }

    /**
     * Sets the start text to output when an {@link Object} is output in summary mode.
     *
     * <p>
     * This is output before the size value.
     * </p>
     *
     * <p>
     * {@code null} is accepted, but will be converted to an empty String.
     * </p>
     *
     * @param summaryObjectStartText The new start of summary text.
     */
    protected void setSummaryObjectStartText(final String summaryObjectStartText) {
        this.summaryObjectStartText = ObjectUtils.toString(summaryObjectStartText);
    }

    /**
     * Sets whether to use the class name.
     *
     * @param useClassName The new useClassName flag.
     */
    protected void setUseClassName(final boolean useClassName) {
        this.useClassName = useClassName;
    }

    /**
     * Sets whether to use the field names passed in.
     *
     * @param useFieldNames The new useFieldNames flag.
     */
    protected void setUseFieldNames(final boolean useFieldNames) {
        this.useFieldNames = useFieldNames;
    }

    /**
     * Sets whether to use the identity hash code.
     *
     * @param useIdentityHashCode The new useIdentityHashCode flag.
     */
    protected void setUseIdentityHashCode(final boolean useIdentityHashCode) {
        this.useIdentityHashCode = useIdentityHashCode;
    }


    /**
     * Sets whether to output short or long class names.
     *
     * @param useShortClassName The new useShortClassName flag.
     * @since 2.0
     */
    protected void setUseShortClassName(final boolean useShortClassName) {
        this.useShortClassName = useShortClassName;
    }

    /**
     * Starts an output while preserving the enclosing registration.
     *
     * <p>
     * Builders invoke {@link #appendStart(StringBuffer, Object)} so that overrides run. Direct calls have already entered that method.
     * </p>
     *
     * @param builder the builder starting this output, or {@code null} for a direct call.
     * @param buffer the output buffer.
     * @param object the object being formatted.
     * @param part whether the builder formats one part of a larger output.
     * @return the registration joined by this output, or {@code null} for an output tracked by buffer or a null root.
     */
    final RootRegistration start(final ToStringBuilder builder, final StringBuffer buffer, final Object object, final boolean part) {
        final RootRegistry roots = roots();
        final Output borrowed = builder == null ? roots.getOutput(buffer, object) : null;
        final RootRegistration borrowedRegistration = borrowed == null ? null : borrowed.registration;
        final RootRegistration previous = roots.starting;
        final StringBuffer previousBuffer = roots.startingBuffer;
        final ToStringStyle previousStyle = roots.startingStyle;
        roots.starting = borrowed == null ? roots.registerRoot(buffer, object, builder != null, part) : null;
        roots.startingBuffer = buffer;
        roots.startingStyle = builder == null ? null : this;
        boolean started = false;
        try {
            if (builder == null) {
                appendStartDetails(buffer, object);
            } else {
                builder.appenTraversal(() -> appendStart(buffer, object));
            }
            started = true;
            return roots.starting;
        } finally {
            final RootRegistration registration = roots.starting;
            roots.startingStyle = previousStyle;
            roots.startingBuffer = previousBuffer;
            roots.starting = previous;
            if (borrowed != null) {
                if (!started && borrowed.registration != borrowedRegistration) {
                    borrowed.release(object);
                }
            } else if (!started) {
                releaseOutput(buffer, object, registration);
            } else if (registration != null && !isRegistered(object)) {
                releaseRoot(object, registration);
            }
            roots.removeIfEmpty();
        }
    }
}
