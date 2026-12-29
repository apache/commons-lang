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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

import org.apache.commons.lang3.arch.Processor;
import org.apache.commons.lang3.arch.Processor.Arch;
import org.apache.commons.lang3.arch.Processor.Type;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.SetSystemProperty;

/**
 * Test class for {@link ArchUtils}.
 */
class ArchUtilsTest extends AbstractLangTest {

    @ParameterizedTest
    @EnumSource(Arch.class)
    void testArchLabels(final Arch arch) {
        assertFalse(arch.getLabel().isEmpty());
    }

    @Test
    void testGetProcessor() {
        assertSame(ArchUtils.getProcessor(SystemProperties.getOsArch()), ArchUtils.getProcessor());
    }

    @ParameterizedTest
    @CsvSource({
        "aarch64, BIT_64, AARCH_64, AArch64, aarch64",
        "arm64, BIT_64, AARCH_64, AArch64, aarch64",
        "arm, BIT_32, ARM, ARM, arm",
        "arm32, BIT_32, ARM, ARM, arm",
        "armv7l, BIT_32, ARM, ARM, arm",
        "ia64_32, BIT_32, IA_64, IA-64, ia64_32",
        "ia64n, BIT_32, IA_64, IA-64, ia64_32",
        "ia64, BIT_64, IA_64, IA-64, ia64",
        "itanium64, BIT_64, IA_64, IA-64, ia64",
        "ia64w, BIT_64, IA_64, IA-64, ia64",
        "loongarch64, BIT_64, LOONGARCH, LoongArch, loongarch64",
        "mips, BIT_32, MIPS, MIPS, mips",
        "mips32, BIT_32, MIPS, MIPS, mips",
        "mips32el, BIT_32, MIPS, MIPS, mips",
        "mipsel, BIT_32, MIPS, MIPS, mips",
        "mips64, BIT_64, MIPS, MIPS, mips64",
        "mips64el, BIT_64, MIPS, MIPS, mips64",
        "ppc, BIT_32, PPC, PPC, ppc",
        "ppc32, BIT_32, PPC, PPC, ppc",
        "ppcle, BIT_32, PPC, PPC, ppc",
        "ppc32le, BIT_32, PPC, PPC, ppc",
        "power, BIT_32, PPC, PPC, ppc",
        "powerpc, BIT_32, PPC, PPC, ppc",
        "power_pc, BIT_32, PPC, PPC, ppc",
        "power_rs, BIT_32, PPC, PPC, ppc",
        "ppc64, BIT_64, PPC, PPC, ppc64",
        "powerpc64le, BIT_64, PPC, PPC, ppc64",
        "power64le, BIT_64, PPC, PPC, ppc64",
        "ppc64le, BIT_64, PPC, PPC, ppc64",
        "power64, BIT_64, PPC, PPC, ppc64",
        "powerpc64, BIT_64, PPC, PPC, ppc64",
        "power_pc64, BIT_64, PPC, PPC, ppc64",
        "power_rs64, BIT_64, PPC, PPC, ppc64",
        "riscv32, BIT_32, RISC_V, RISC-V, riscv32",
        "riscv64, BIT_64, RISC_V, RISC-V, riscv64",
        "s390, BIT_32, S390, S390, s390",
        "s390x, BIT_64, S390, S390, s390x",
        "sparc, BIT_32, SPARC, SPARC, sparc",
        "sparc32, BIT_32, SPARC, SPARC, sparc",
        "sparcv9, BIT_64, SPARC, SPARC, sparcv9",
        "sparc64, BIT_64, SPARC, SPARC, sparcv9",
        "x86, BIT_32, X86, x86, x86",
        "x86_32, BIT_32, X86, x86, x86",
        "ia32, BIT_32, X86, x86, x86",
        "i386, BIT_32, X86, x86, x86",
        "i486, BIT_32, X86, x86, x86",
        "i586, BIT_32, X86, x86, x86",
        "i686, BIT_32, X86, x86, x86",
        "pentium, BIT_32, X86, x86, x86",
        "x86_64, BIT_64, X86, x86, x86_64",
        "x64, BIT_64, X86, x86, x86_64",
        "x86-64, BIT_64, X86, x86, x86_64",
        "ia32e, BIT_64, X86, x86, x86_64",
        "amd64, BIT_64, X86, x86, x86_64",
        "em64t, BIT_64, X86, x86, x86_64",
        "universal, BIT_64, X86, x86, x86_64"
    })
    void testGetProcessorByName(final String name, final Arch arch, final Type type, final String label, final String canonicalName) {
        final Processor processor = ArchUtils.getProcessor(name);
        assertNotNull(processor);
        assertSame(ArchUtils.getProcessor(canonicalName), processor);
        assertEquals(arch, processor.getArch());
        assertEquals(type, processor.getType());
        assertEquals(label, processor.getType().getLabel());
        assertEquals(label + " " + arch.getLabel(), processor.toString());
        assertEquals(arch == Arch.BIT_32, processor.is32Bit());
        assertEquals(arch == Arch.BIT_64, processor.is64Bit());
        assertEquals(type == Type.AARCH_64, processor.isAarch64());
        assertEquals(type == Type.ARM, processor.isArm());
        assertEquals(type == Type.IA_64, processor.isIA64());
        assertEquals(type == Type.LOONGARCH, processor.isLoongArch());
        assertEquals(type == Type.MIPS, processor.isMips());
        assertEquals(type == Type.PPC, processor.isPPC());
        assertEquals(type == Type.RISC_V, processor.isRISCV());
        assertEquals(type == Type.S390, processor.isS390());
        assertEquals(type == Type.SPARC, processor.isSparc());
        assertEquals(type == Type.X86, processor.isX86());
    }

    @Test
    @SetSystemProperty(key = SystemProperties.OS_ARCH, value = "unsupported")
    void testGetProcessorUnsupportedJvm() {
        assertNull(ArchUtils.getProcessor());
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = { "NA", "AMD64", " x86", "arm " })
    void testGetProcessorUnsupportedName(final String name) {
        assertNull(ArchUtils.getProcessor(name));
    }

    @ParameterizedTest
    @EnumSource(Type.class)
    void testTypeLabels(final Type type) {
        assertFalse(type.getLabel().isEmpty());
    }
}
