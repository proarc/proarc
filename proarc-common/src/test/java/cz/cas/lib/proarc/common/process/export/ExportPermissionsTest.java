/*
 * Copyright (C) 2026 Lukas Sykora
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 */
package cz.cas.lib.proarc.common.process.export;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.charset.StandardCharsets;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.Locale;
import org.apache.commons.configuration2.BaseConfiguration;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

class ExportPermissionsTest {

    @TempDir
    Path tempDir;

    @Test
    void missingPropertiesKeepExistingDefaults() {
        ExportPermissions permissions = ExportPermissions.getOptions(new BaseConfiguration());
        assertEquals(PosixFilePermissions.fromString("rwxr-xr-x"), permissions.getDirectoryPermissions());
        assertEquals(PosixFilePermissions.fromString("rw-r--r--"), permissions.getFilePermissions());
    }

    @ParameterizedTest
    @CsvSource({"000,---------", "777,rwxrwxrwx", "775,rwxrwxr-x", "664,rw-rw-r--",
            "750,rwxr-x---", "640,rw-r-----", "123,--x-w--wx"})
    void parsesOctalPermissions(String mode, String symbolic) {
        BaseConfiguration config = new BaseConfiguration();
        config.setProperty(ExportPermissions.PROP_DIRECTORY, mode);
        config.setProperty(ExportPermissions.PROP_FILE, mode);
        ExportPermissions permissions = ExportPermissions.getOptions(config);
        assertEquals(PosixFilePermissions.fromString(symbolic), permissions.getDirectoryPermissions());
        assertEquals(PosixFilePermissions.fromString(symbolic), permissions.getFilePermissions());
    }

    @ParameterizedTest
    @ValueSource(strings = {"", " ", "778", "-755", "75", "0755", "1755", "rwxr-xr-x", "abc"})
    void rejectsInvalidValuesForEitherProperty(String mode) {
        for (String property : new String[]{ExportPermissions.PROP_DIRECTORY, ExportPermissions.PROP_FILE}) {
            BaseConfiguration config = new BaseConfiguration();
            config.setProperty(property, mode);
            IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
                    () -> ExportPermissions.getOptions(config));
            assertTrue(error.getMessage().contains(property));
        }
    }

    @Test
    void individualOverridesKeepOtherDefault() {
        BaseConfiguration config = new BaseConfiguration();
        config.setProperty(ExportPermissions.PROP_FILE, " 660 ");
        ExportPermissions permissions = ExportPermissions.getOptions(config);
        assertEquals(PosixFilePermissions.fromString("rwxr-xr-x"), permissions.getDirectoryPermissions());
        assertEquals(PosixFilePermissions.fromString("rw-rw----"), permissions.getFilePermissions());

        config.clearProperty(ExportPermissions.PROP_FILE);
        config.setProperty(ExportPermissions.PROP_DIRECTORY, "770");
        permissions = ExportPermissions.getOptions(config);
        assertEquals(PosixFilePermissions.fromString("rwxrwx---"), permissions.getDirectoryPermissions());
        assertEquals(PosixFilePermissions.fromString("rw-r--r--"), permissions.getFilePermissions());
    }

    @Test
    void appliesPermissionsRecursively() throws Exception {
        assumeTrue(Files.getFileStore(tempDir).supportsFileAttributeView("posix"));
        Path root = Files.createDirectory(tempDir.resolve("package"));
        Path nested = Files.createDirectory(root.resolve("nested"));
        Path file = Files.createFile(nested.resolve("metadata.xml"));
        BaseConfiguration config = new BaseConfiguration();
        config.setProperty(ExportPermissions.PROP_DIRECTORY, "750");
        config.setProperty(ExportPermissions.PROP_FILE, "640");

        ExportPermissions.getOptions(config).apply(root.toFile());

        assertEquals(PosixFilePermissions.fromString("rwxr-x---"), Files.getPosixFilePermissions(root));
        assertEquals(PosixFilePermissions.fromString("rwxr-x---"), Files.getPosixFilePermissions(nested));
        assertEquals(PosixFilePermissions.fromString("rw-r-----"), Files.getPosixFilePermissions(file));
    }

    @Test
    void missingTargetIsIgnored() throws Exception {
        ExportPermissions.DEFAULT.apply(tempDir.resolve("missing").toFile());
    }

    @Test
    void windowsLeavesExistingFilesUntouched() throws Exception {
        assumeTrue(System.getProperty("os.name").toLowerCase(Locale.ROOT).contains("win"));
        Path file = tempDir.resolve("metadata.xml");
        Files.write(file, "metadata".getBytes(StandardCharsets.UTF_8));
        ExportPermissions.DEFAULT.apply(tempDir.toFile());
        assertEquals("metadata", new String(Files.readAllBytes(file), StandardCharsets.UTF_8));
    }
}
