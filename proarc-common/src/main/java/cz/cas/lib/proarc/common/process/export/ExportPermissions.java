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

import java.io.File;
import java.io.IOException;
import java.nio.file.FileVisitResult;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.SimpleFileVisitor;
import java.nio.file.attribute.BasicFileAttributes;
import java.nio.file.attribute.PosixFilePermission;
import java.util.Collections;
import java.util.EnumSet;
import java.util.Locale;
import java.util.Set;
import org.apache.commons.configuration2.Configuration;

/** POSIX permissions applied recursively to exported packages. */
public final class ExportPermissions {

    static final String PROP_DIRECTORY = "export.permissions.directory";
    static final String PROP_FILE = "export.permissions.file";
    public static final ExportPermissions DEFAULT = new ExportPermissions("755", "644");

    private final Set<PosixFilePermission> directoryPermissions;
    private final Set<PosixFilePermission> filePermissions;

    private ExportPermissions(String directory, String file) {
        directoryPermissions = parse(PROP_DIRECTORY, directory);
        filePermissions = parse(PROP_FILE, file);
    }

    public static ExportPermissions getOptions(Configuration config) {
        return new ExportPermissions(config.getString(PROP_DIRECTORY, "755"),
                config.getString(PROP_FILE, "644"));
    }

    public Set<PosixFilePermission> getDirectoryPermissions() {
        return directoryPermissions;
    }

    public Set<PosixFilePermission> getFilePermissions() {
        return filePermissions;
    }

    private static Set<PosixFilePermission> parse(String property, String value) {
        String mode = value.trim();
        if (!mode.matches("[0-7]{3}")) {
            throw new IllegalArgumentException("Invalid " + property + ": '" + value
                    + "'. Expected three octal digits (000-777).");
        }
        int bits = Integer.parseInt(mode, 8);
        PosixFilePermission[] permissions = PosixFilePermission.values();
        Set<PosixFilePermission> result = EnumSet.noneOf(PosixFilePermission.class);
        for (int i = 0; i < permissions.length; i++) {
            if ((bits & (1 << (8 - i))) != 0) {
                result.add(permissions[i]);
            }
        }
        return Collections.unmodifiableSet(result);
    }

    public void apply(File target) throws IOException {
        if (!target.exists() || System.getProperty("os.name").toLowerCase(Locale.ROOT).contains("win")) {
            return;
        }
        Files.walkFileTree(target.toPath(), new SimpleFileVisitor<Path>() {
            @Override
            public FileVisitResult visitFile(Path file, BasicFileAttributes attrs) throws IOException {
                if (!attrs.isSymbolicLink()) {
                    Files.setPosixFilePermissions(file, filePermissions);
                }
                return FileVisitResult.CONTINUE;
            }

            @Override
            public FileVisitResult postVisitDirectory(Path directory, IOException error) throws IOException {
                if (error != null) {
                    throw error;
                }
                // Change directories last so restrictive modes do not prevent traversal.
                Files.setPosixFilePermissions(directory, directoryPermissions);
                return FileVisitResult.CONTINUE;
            }
        });
    }
}
