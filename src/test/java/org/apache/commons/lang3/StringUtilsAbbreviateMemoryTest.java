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

package org.apache.commons.lang3;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/**
 * Checks that abbreviating a small window does not copy the entire suffix.
 */
class StringUtilsAbbreviateMemoryTest extends AbstractLangTest {

    /**
     * Runs the abbreviation in a separate JVM with a bounded heap.
     */
    public static final class MemoryProbe {

        /**
         * Keeps the source buffer live while abbreviating the String created from it.
         *
         * @param args Unused.
         */
        public static void main(final String[] args) {
            // The buffer and UTF-16 String fit in 96 MiB. A third copy of nearly 34 MB does not.
            final char[] buffer = new char[17_000_000];
            Arrays.fill(buffer, '\u0101');
            final String source = new String(buffer);
            final String result = StringUtils.abbreviate(source, 5, 10);
            if (!result.equals("..." + new String(buffer, 5, 4) + "...")) {
                throw new AssertionError("Unexpected abbreviation: " + result);
            }
            System.out.println("Completed abbreviation memory check");
        }
    }

    @Test
    void testAbbreviateWithBoundedHeap(@TempDir final Path tempDir) throws Exception {
        final Path java = Paths.get(System.getProperty("java.home"), "bin", SystemUtils.IS_OS_WINDOWS ? "java.exe" : "java");
        final String classPath = Paths.get(MemoryProbe.class.getProtectionDomain().getCodeSource().getLocation().toURI()) + File.pathSeparator
                + Paths.get(StringUtils.class.getProtectionDomain().getCodeSource().getLocation().toURI());
        final Path log = tempDir.resolve("memory-probe.log");
        final Process process = new ProcessBuilder(java.toString(), "-Xmx96m", "-Xmn8m", "-cp", classPath, MemoryProbe.class.getName())
                .redirectErrorStream(true).redirectOutput(log.toFile()).start();
        try {
            assertTrue(process.waitFor(60, TimeUnit.SECONDS), "The memory probe must finish within its time limit");
            final String output = new String(Files.readAllBytes(log), StandardCharsets.UTF_8);
            assertEquals(0, process.exitValue(), output);
            assertTrue(output.contains("Completed abbreviation memory check"), output);
        } finally {
            process.destroyForcibly();
            assertTrue(process.waitFor(10, TimeUnit.SECONDS), "The child JVM must terminate even if the test fails");
        }
    }
}
