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

import java.util.HashMap;
import java.util.Map;

import org.apache.commons.lang3.arch.Processor;
import org.apache.commons.lang3.arch.Processor.Arch;
import org.apache.commons.lang3.arch.Processor.Type;
import org.apache.commons.lang3.stream.Streams;

/**
 * Identifies processors by the {@code os.arch} system property.
 *
 * <p>
 * The architecture reported by the JVM can differ from the architecture of the host operating system.
 * </p>
 *
 * @since 3.6
 */
public class ArchUtils {

    private static final Map<String, Processor> ARCH_TO_PROCESSOR = new HashMap<>();

    static {
        addProcessors(Arch.BIT_64, Type.AARCH_64, "aarch64", "arm64");
        addProcessors(Arch.BIT_32, Type.ARM, "arm", "arm32", "armv7l");
        addProcessors(Arch.BIT_32, Type.IA_64, "ia64_32", "ia64n");
        addProcessors(Arch.BIT_64, Type.IA_64, "ia64", "itanium64", "ia64w");
        addProcessors(Arch.BIT_64, Type.LOONGARCH, "loongarch64");
        addProcessors(Arch.BIT_32, Type.MIPS, "mips", "mips32", "mips32el", "mipsel");
        addProcessors(Arch.BIT_64, Type.MIPS, "mips64", "mips64el");
        addProcessors(Arch.BIT_32, Type.PPC, "ppc", "ppc32", "ppcle", "ppc32le", "power", "powerpc", "power_pc", "power_rs");
        addProcessors(Arch.BIT_64, Type.PPC, "ppc64", "powerpc64le", "power64le", "ppc64le", "power64", "powerpc64", "power_pc64", "power_rs64");
        addProcessors(Arch.BIT_32, Type.RISC_V, "riscv32");
        addProcessors(Arch.BIT_64, Type.RISC_V, "riscv64");
        addProcessors(Arch.BIT_32, Type.S390, "s390");
        addProcessors(Arch.BIT_64, Type.S390, "s390x");
        addProcessors(Arch.BIT_32, Type.SPARC, "sparc", "sparc32");
        addProcessors(Arch.BIT_64, Type.SPARC, "sparcv9", "sparc64");
        addProcessors(Arch.BIT_32, Type.X86, "x86", "x86_32", "ia32", "i386", "i486", "i586", "i686", "pentium");
        addProcessors(Arch.BIT_64, Type.X86, "x86_64", "x64", "x86-64", "ia32e", "amd64", "em64t", "universal");
    }

    /**
     * Registers one processor for all the given architecture names.
     *
     * @param arch The processor architecture.
     * @param type The processor type.
     * @param keys The corresponding {@code os.arch} values.
     * @throws IllegalStateException if a name is already registered.
     */
    private static void addProcessors(final Arch arch, final Type type, final String... keys) {
        final Processor processor = new Processor(arch, type);
        Streams.of(keys).forEach(key -> {
            if (ARCH_TO_PROCESSOR.putIfAbsent(key, processor) != null) {
                throw new IllegalStateException("Key " + key + " already exists in processor map");
            }
        });
    }

    /**
     * Gets the processor for the current JVM.
     *
     * @return The corresponding processor, or {@code null} if {@code os.arch} is unknown or unavailable.
     * @see #getProcessor(String)
     */
    public static Processor getProcessor() {
        return getProcessor(SystemProperties.getOsArch());
    }

    /**
     * Gets the processor for the given {@code os.arch} value.
     *
     * @param value The case-sensitive architecture name, such as {@code arm}, {@code aarch64}, or {@code s390x}.
     * @return The corresponding processor, or {@code null} if the value is unknown or {@code null}.
     */
    public static Processor getProcessor(final String value) {
        return ARCH_TO_PROCESSOR.get(value);
    }

    /**
     * Make private in 4.0.
     *
     * @deprecated TODO Make private in 4.0.
     */
    @Deprecated
    public ArchUtils() {
        // empty
    }

}
