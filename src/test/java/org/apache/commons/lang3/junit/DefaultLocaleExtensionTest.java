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

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.fail;

import java.lang.reflect.Proxy;
import java.util.Locale;
import java.util.Optional;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.AfterEachCallback;
import org.junit.jupiter.api.extension.BeforeEachCallback;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.extension.ExtensionContext;
import org.junit.jupiter.api.parallel.ResourceLock;
import org.junit.jupiter.api.parallel.Resources;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.junit.platform.engine.discovery.DiscoverySelectors;
import org.junit.platform.launcher.core.LauncherDiscoveryRequestBuilder;
import org.junit.platform.launcher.core.LauncherFactory;
import org.junit.platform.launcher.listeners.SummaryGeneratingListener;
import org.junit.platform.launcher.listeners.TestExecutionSummary;
import org.junitpioneer.jupiter.DefaultLocale;
import org.junitpioneer.jupiter.ReadsDefaultLocale;
import org.junitpioneer.jupiter.WritesDefaultLocale;

/**
 * Tests restoration after method, class, nested, and parameterized locale changes using the actual JUnit extension lifecycle.
 *
 * <p>
 * The harness uses a JUnit resource lock instead of {@link WritesDefaultLocale} so that it does not activate the extension for every test. Each locale-writing
 * scenario must be detected through its own Pioneer annotation. Static failure fixtures are launched explicitly and are not nested tests of this class.
 * </p>
 */
@ExtendWith({DefaultLocaleExtensionTest.VerifyLocales.class, DefaultLocaleExtension.class})
@ResourceLock(Resources.LOCALE)
class DefaultLocaleExtensionTest {

    /**
     * Tests class defaults and method overrides.
     */
    @Nested
    @DefaultLocale(language = "de")
    class ClassLocale {

        /**
         * Tests that the class-level locale is installed.
         */
        @Test
        void testClassLocale() {
            assertDefaultLocales(Locale.GERMAN);
        }

        /**
         * Tests that a method annotation overrides the class annotation.
         */
        @Test
        @DefaultLocale(language = "fr", country = "FR")
        void testMethodOverride() {
            assertDefaultLocales(Locale.FRANCE);
        }
    }

    /**
     * Provides an unannotated context for checking that restoration state is not created.
     */
    static class NoLocaleAnnotation {
        // No locale annotations.
    }

    /**
     * Provides a read-only context for checking that restoration state is not created.
     */
    @ReadsDefaultLocale
    static class ReadOnlyLocale {
        // Reading the locale must not enable restoration.
    }

    /**
     * Fails during setup after Pioneer has changed the default locale.
     */
    @DefaultLocale("de")
    static class SetupFailure extends AbstractLangTest {

        /**
         * Deliberately fails before the test body is invoked.
         */
        @BeforeEach
        void failSetup() {
            throw new IllegalStateException("Expected setup failure");
        }

        /**
         * Must be skipped because setup failed.
         */
        @Test
        void testBody() {
            fail("The test body must not run after setup fails");
        }
    }

    /**
     * Fails in the test body after Pioneer has changed the default locale.
     */
    static class TestFailure extends AbstractLangTest {

        /**
         * Deliberately fails after checking the configured locale.
         */
        @Test
        @DefaultLocale("tr")
        void testBody() {
            assertDefaultLocales(Locale.forLanguageTag("tr"));
            throw new IllegalStateException("Expected test failure");
        }
    }

    /**
     * Installs distinct defaults before the extension under test and verifies their restoration afterward.
     */
    static class VerifyLocales implements BeforeEachCallback, AfterEachCallback {

        /**
         * Namespace for the surrounding test process's original defaults.
         */
        private static final ExtensionContext.Namespace NAMESPACE = ExtensionContext.Namespace.create(VerifyLocales.class);

        @Override
        public void afterEach(final ExtensionContext context) {
            final Locale[] original = context.getStore(NAMESPACE).remove(this, Locale[].class);
            try {
                assertEquals(Locale.US, Locale.getDefault());
                assertEquals(Locale.FRANCE, Locale.getDefault(Locale.Category.DISPLAY));
                assertEquals(Locale.GERMANY, Locale.getDefault(Locale.Category.FORMAT));
            } finally {
                Locale.setDefault(original[0]);
                Locale.setDefault(Locale.Category.DISPLAY, original[1]);
                Locale.setDefault(Locale.Category.FORMAT, original[2]);
            }
        }

        @Override
        public void beforeEach(final ExtensionContext context) {
            context.getStore(NAMESPACE).put(this, new Locale[] {
                Locale.getDefault(), Locale.getDefault(Locale.Category.DISPLAY), Locale.getDefault(Locale.Category.FORMAT)
            });
            Locale.setDefault(Locale.US);
            Locale.setDefault(Locale.Category.DISPLAY, Locale.FRANCE);
            Locale.setDefault(Locale.Category.FORMAT, Locale.GERMANY);
        }
    }

    /**
     * Asserts that the overall default and both categories match the requested locale.
     *
     * @param expected The expected locale.
     */
    private static void assertDefaultLocales(final Locale expected) {
        assertEquals(expected, Locale.getDefault());
        assertEquals(expected, Locale.getDefault(Locale.Category.DISPLAY));
        assertEquals(expected, Locale.getDefault(Locale.Category.FORMAT));
    }

    /**
     * Runs an intentionally failing fixture and verifies that the failure does not prevent locale restoration.
     *
     * @param fixture The fixture class to launch.
     * @param expectedMessage The expected failure message.
     */
    private static void assertFailureRestoresLocales(final Class<?> fixture, final String expectedMessage) {
        final SummaryGeneratingListener listener = new SummaryGeneratingListener();
        LauncherFactory.create().execute(LauncherDiscoveryRequestBuilder.request()
                .selectors(DiscoverySelectors.selectClass(fixture))
                .configurationParameter("junit.jupiter.execution.parallel.enabled", "false")
                .build(), listener);
        final TestExecutionSummary summary = listener.getSummary();
        assertEquals(1, summary.getTestsStartedCount());
        assertEquals(1, summary.getTestsFailedCount());
        assertEquals(0, summary.getContainersFailedCount());
        assertEquals(1, summary.getFailures().size());
        final IllegalStateException exception = assertInstanceOf(IllegalStateException.class, summary.getFailures().get(0).getException());
        assertEquals(expectedMessage, exception.getMessage());
        assertEquals(Locale.US, Locale.getDefault());
        assertEquals(Locale.FRANCE, Locale.getDefault(Locale.Category.DISPLAY));
        assertEquals(Locale.GERMANY, Locale.getDefault(Locale.Category.FORMAT));
    }

    /**
     * Tests restoration after a test changes both the overall and category-specific defaults.
     *
     * @param languageTag The locale to install.
     */
    @ParameterizedTest
    @ValueSource(strings = {"ja-JP", "tr"})
    @WritesDefaultLocale
    void testManualLocaleChange(final String languageTag) {
        Locale.setDefault(Locale.forLanguageTag(languageTag));
        Locale.setDefault(Locale.Category.DISPLAY, Locale.ITALY);
        Locale.setDefault(Locale.Category.FORMAT, Locale.CANADA);
    }

    /**
     * Tests a method-level locale annotation.
     */
    @Test
    @DefaultLocale("tr")
    void testMethodLocale() {
        assertDefaultLocales(Locale.forLanguageTag("tr"));
    }

    /**
     * Tests cleanup after a failing setup method.
     */
    @Test
    void testRestoresAfterSetupFailure() {
        assertFailureRestoresLocales(SetupFailure.class, "Expected setup failure");
    }

    /**
     * Tests cleanup after a failing test method.
     */
    @Test
    void testRestoresAfterTestFailure() {
        assertFailureRestoresLocales(TestFailure.class, "Expected test failure");
    }

    /**
     * Tests that unannotated and read-only contexts never request restoration storage.
     *
     * @param element The class supplying the context's annotations.
     */
    @ParameterizedTest
    @ValueSource(classes = {NoLocaleAnnotation.class, ReadOnlyLocale.class})
    void testSkipsRestorationState(final Class<?> element) {
        final ExtensionContext context = (ExtensionContext) Proxy.newProxyInstance(ExtensionContext.class.getClassLoader(),
                new Class<?>[] {ExtensionContext.class}, (proxy, method, args) -> {
                    switch (method.getName()) {
                    case "getElement":
                        return Optional.of(element);
                    case "getParent":
                        return Optional.empty();
                    default:
                        throw new AssertionError("Read-only contexts must not request restoration storage: " + method.getName());
                    }
                });
        assertDoesNotThrow(() -> new DefaultLocaleExtension().beforeEach(context));
    }

    /**
     * Tests preserving distinct categories when the test does not change them.
     */
    @Test
    void testUnchangedLocales() {
        assertEquals(Locale.US, Locale.getDefault());
        assertEquals(Locale.FRANCE, Locale.getDefault(Locale.Category.DISPLAY));
        assertEquals(Locale.GERMANY, Locale.getDefault(Locale.Category.FORMAT));
    }
}
