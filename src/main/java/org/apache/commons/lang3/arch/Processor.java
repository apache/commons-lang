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
package org.apache.commons.lang3.arch;

import org.apache.commons.lang3.ObjectUtils;

/**
 * Represents a microprocessor and defines some properties like architecture and type.
 *
 * @since 3.6
 */
public class Processor {

    /**
     * Enumerates the architecture of a microprocessor.
     * <p>
     * The architecture represents the bit value of the microprocessor. The following architectures are defined:
     * </p>
     * <ul>
     * <li>32-bit</li>
     * <li>64-bit</li>
     * <li>Unknown</li>
     * </ul>
     */
    public enum Arch {

        /**
         * A 32-bit processor architecture.
         */
        BIT_32("32-bit"),

        /**
         * A 64-bit processor architecture.
         */
        BIT_64("64-bit"),

        /**
         * An unknown-bit processor architecture.
         */
        UNKNOWN("Unknown");

        /**
         * A label suitable for display.
         */
        private final String label;

        Arch(final String label) {
            this.label = label;
        }

        /**
         * Gets the label suitable for display.
         *
         * @return The label.
         * @since 3.10
         */
        public String getLabel() {
            return label;
        }
    }

    /**
     * Enumerates types of a microprocessor.
     * <p>
     * The following types are defined:
     * </p>
     * <ul>
     * <li>AArch64</li>
     * <li>ARM (32-bit)</li>
     * <li>LoongArch</li>
     * <li>MIPS</li>
     * <li>S390</li>
     * <li>SPARC</li>
     * <li>x86</li>
     * <li>IA-64</li>
     * <li>PPC</li>
     * <li>RISC-V</li>
     * <li>Unknown</li>
     * </ul>
     */
    public enum Type {

        /**
         * ARM 64-bit.
         *
         * @since 3.13.0
         */
        AARCH_64("AArch64"),

        /**
         * Intel x86 series of instruction set architectures.
         */
        X86("x86"),

        /**
         * Intel Itanium 64-bit architecture.
         */
        IA_64("IA-64"),

        /**
         * Apple–IBM–Motorola PowerPC architecture.
         */
        PPC("PPC"),

        /**
         * RISC-V architecture.
         *
         * @since 3.14.0
         */
        RISC_V("RISC-V"),

        /**
         * Unknown architecture.
         */
        UNKNOWN("Unknown"),

        /**
         * 32-bit ARM architecture.
         *
         * @since 3.23.0
         */
        ARM("ARM"),

        /**
         * LoongArch architecture.
         *
         * @since 3.23.0
         */
        LOONGARCH("LoongArch"),

        /**
         * MIPS architecture.
         *
         * @since 3.23.0
         */
        MIPS("MIPS"),

        /**
         * IBM S/390 architecture.
         *
         * @since 3.23.0
         */
        S390("S390"),

        /**
         * SPARC architecture.
         *
         * @since 3.23.0
         */
        SPARC("SPARC");

        /**
         * A label suitable for display.
         */
        private final String label;

        Type(final String label) {
            this.label = label;
        }

        /**
         * Gets the label suitable for display.
         *
         * @return The label.
         * @since 3.13.0
         */
        public String getLabel() {
            return label;
        }

    }

    private final Arch arch;
    private final Type type;

    /**
     * Constructs a processor with the given architecture and type.
     *
     * @param arch The processor architecture, or {@code null} for {@link Arch#UNKNOWN}.
     * @param type The processor type, or {@code null} for {@link Type#UNKNOWN}.
     */
    public Processor(final Arch arch, final Type type) {
        this.arch = ObjectUtils.getIfNull(arch, Arch.UNKNOWN);
        this.type = ObjectUtils.getIfNull(type, Type.UNKNOWN);
    }

    /**
     * Gets the processor architecture.
     *
     * @return The processor architecture, never {@code null}.
     */
    public Arch getArch() {
        return arch;
    }

    /**
     * Gets the processor type.
     *
     * @return The processor type, never {@code null}.
     */
    public Type getType() {
        return type;
    }

    /**
     * Tests whether this is a 32-bit processor.
     *
     * @return {@code true} if the processor architecture is {@link Arch#BIT_32}.
     */
    public boolean is32Bit() {
        return Arch.BIT_32 == arch;
    }

    /**
     * Tests whether this is a 64-bit processor.
     *
     * @return {@code true} if the processor architecture is {@link Arch#BIT_64}.
     */
    public boolean is64Bit() {
        return Arch.BIT_64 == arch;
    }

    /**
     * Tests whether this is an AArch64 processor.
     *
     * @return {@code true} if the processor type is {@link Type#AARCH_64}.
     * @since 3.13.0
     */
    public boolean isAarch64() {
        return Type.AARCH_64 == type;
    }

    /**
     * Tests whether this is a 32-bit ARM processor.
     *
     * @return {@code true} if the processor type is {@link Type#ARM}.
     * @since 3.23.0
     */
    public boolean isArm() {
        return Type.ARM == type;
    }

    /**
     * Tests whether this is an Intel Itanium processor.
     *
     * @return {@code true} if the processor type is {@link Type#IA_64}.
     */
    public boolean isIA64() {
        return Type.IA_64 == type;
    }

    /**
     * Tests whether this is a LoongArch processor.
     *
     * @return {@code true} if the processor type is {@link Type#LOONGARCH}.
     * @since 3.23.0
     */
    public boolean isLoongArch() {
        return Type.LOONGARCH == type;
    }

    /**
     * Tests whether this is a MIPS processor.
     *
     * @return {@code true} if the processor type is {@link Type#MIPS}.
     * @since 3.23.0
     */
    public boolean isMips() {
        return Type.MIPS == type;
    }

    /**
     * Tests whether this is a PowerPC processor.
     *
     * @return {@code true} if the processor type is {@link Type#PPC}.
     */
    public boolean isPPC() {
        return Type.PPC == type;
    }

    /**
     * Tests whether this is a RISC-V processor.
     *
     * @return {@code true} if the processor type is {@link Type#RISC_V}.
     * @since 3.14.0
     */
    public boolean isRISCV() {
        return Type.RISC_V == type;
    }

    /**
     * Tests whether this is an IBM S/390 processor.
     *
     * @return {@code true} if the processor type is {@link Type#S390}.
     * @since 3.23.0
     */
    public boolean isS390() {
        return Type.S390 == type;
    }

    /**
     * Tests whether this is a SPARC processor.
     *
     * @return {@code true} if the processor type is {@link Type#SPARC}.
     * @since 3.23.0
     */
    public boolean isSparc() {
        return Type.SPARC == type;
    }

    /**
     * Tests whether this is an x86 processor.
     *
     * @return {@code true} if the processor type is {@link Type#X86}.
     */
    public boolean isX86() {
        return Type.X86 == type;
    }

    @Override
    public String toString() {
        return type.getLabel() + " " + arch.getLabel();
    }

}
