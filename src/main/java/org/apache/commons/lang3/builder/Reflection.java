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

/**
 * Holds field values for a reflection traversal. Each recursive call uses its own instance.
 */
final class Reflection {

    Object left;
    Object right;

    /**
     * Reads a field from one or two objects. A public field's declaring class or module can still prevent access.
     *
     * @param builder the builder reading the field.
     * @param field the field to read.
     * @param lhs the first object.
     * @param rhs the second object, or null when hashing.
     * @return true if {@link #left} and {@link #right} now contain the field values, which may be null. Ignore both values if this returns false.
     * @throws IllegalArgumentException if a receiver is incompatible with the field or a forced read fails.
     */
    boolean read(final AbstractReflection builder, final Field field, final Object lhs, final Object rhs) {
        if (!builder.prepareField(field)) {
            return false;
        }
        try {
            left = field.get(lhs);
            right = rhs == null ? null : field.get(rhs);
            return true;
        } catch (final IllegalAccessException e) {
            if (builder.isForceAccessible()) {
                throw new IllegalArgumentException(e);
            }
            return false;
        }
    }
}
