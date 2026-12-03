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

package org.apache.commons.lang3.junit;

import java.util.Locale;

import org.junit.jupiter.api.extension.AfterEachCallback;
import org.junit.jupiter.api.extension.BeforeEachCallback;
import org.junit.jupiter.api.extension.ExtensionContext;
import org.junit.platform.commons.support.AnnotationSupport;
import org.junitpioneer.jupiter.DefaultLocale;
import org.junitpioneer.jupiter.WritesDefaultLocale;

/**
 * Preserves all default locale categories around locale-writing tests.
 *
 * <p>
 * JUnit Pioneer 1.9.1, retained for Java 8 test compatibility, saves only {@link Locale#getDefault()} for {@link DefaultLocale}. Its setup and cleanup call
 * {@link Locale#setDefault(Locale)}, which also resets the {@link Locale.Category#DISPLAY} and {@link Locale.Category#FORMAT} defaults. Consequently,
 * independently configured category defaults are lost even when Pioneer restores the overall default correctly.
 * </p>
 *
 * <p>
 * This extension supplements Pioneer's locale selection and resource locking by saving all three defaults and restoring the category defaults after the
 * overall default. It applies to {@link WritesDefaultLocale} on a test method or enclosing test context, including the composed annotation on
 * {@link DefaultLocale}. Tests that only read the default locale do not create restoration state or reset global locale settings.
 * </p>
 *
 * <p>
 * Register this extension before extensions that change the default locale so that it captures the original defaults first and restores them last, including
 * after setup or test failures. Registration on {@link org.apache.commons.lang3.AbstractLangTest} provides this ordering for subclass annotations. The guard
 * remains necessary while the configured Pioneer version does not preserve category-specific defaults.
 * </p>
 */
public class DefaultLocaleExtension implements BeforeEachCallback, AfterEachCallback {

    /**
     * Namespace for each test invocation's restoration callback.
     */
    private static final ExtensionContext.Namespace NAMESPACE = ExtensionContext.Namespace.create(DefaultLocaleExtension.class);

    /**
     * Tests whether the method or an enclosing test context declares that it writes the default locale.
     *
     * @param context The test invocation's context.
     * @return Whether locale restoration is needed.
     */
    private static boolean writesDefaultLocale(final ExtensionContext context) {
        ExtensionContext current = context;
        while (current != null) {
            if (AnnotationSupport.isAnnotated(current.getElement(), WritesDefaultLocale.class)) {
                return true;
            }
            current = current.getParent().orElse(null);
        }
        return false;
    }

    /**
     * Constructs an extension that preserves all default locale categories.
     */
    public DefaultLocaleExtension() {
    }

    @Override
    public void afterEach(final ExtensionContext context) {
        final Runnable restore = context.getStore(NAMESPACE).remove(this, Runnable.class);
        if (restore != null) {
            restore.run();
        }
    }

    @Override
    public void beforeEach(final ExtensionContext context) {
        if (writesDefaultLocale(context)) {
            final Locale defaultLocale = Locale.getDefault();
            final Locale displayLocale = Locale.getDefault(Locale.Category.DISPLAY);
            final Locale formatLocale = Locale.getDefault(Locale.Category.FORMAT);
            context.getStore(NAMESPACE).put(this, (Runnable) () -> {
                Locale.setDefault(defaultLocale);
                Locale.setDefault(Locale.Category.DISPLAY, displayLocale);
                Locale.setDefault(Locale.Category.FORMAT, formatLocale);
            });
        }
    }
}
