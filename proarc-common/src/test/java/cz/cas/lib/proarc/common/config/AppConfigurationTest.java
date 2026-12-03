/*
 * Copyright (C) 2012 Jan Pokorsky
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 */
package cz.cas.lib.proarc.common.config;

import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.OutputStreamWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import org.apache.commons.configuration2.CombinedConfiguration;
import org.apache.commons.configuration2.Configuration;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 *
 * @author Jan Pokorsky
 */
public class AppConfigurationTest {

    private static final String EXPECTED_DEFAULT_VALUE = "defaultValue";
    private static final String TEST_PROPERTY_NAME = "cz.cas.lib.proarc.common.config.testProperty";
    private static final String TEST_DEFAULT_PROPERTY_NAME = "cz.cas.lib.proarc.common.config.testDefaultProperty";

    private AppConfigurationFactory factory;
    private File confHome;
    private File proarcCfg;

    @TempDir
    Path tempDir;

    public AppConfigurationTest() {
    }

    @BeforeAll
    public static void setUpClass() throws Exception {
    }


    @AfterAll
    public static void tearDownClass() throws Exception {
    }

    @BeforeEach
    public void setUp() throws Exception {
        factory = AppConfigurationFactory.getInstance();
        confHome = tempDir.resolve(AppConfiguration.DEFAULT_APP_HOME_NAME).toFile();
        assertNotNull(confHome);
        proarcCfg = new File(confHome, AppConfiguration.CONFIG_FILE_NAME);
        createConfigFile(new Properties(), proarcCfg);
    }

    @AfterEach
    public void tearDown() {
    }

    @Test
    public void testLtpCesnetExportDisabledByDefault() throws Exception {
        assertFalse(factory.create(createEnvironment()).isLtpCesnetExportEnabled());
    }

    @Test
    public void testLtpCesnetExportCanBeEnabled() throws Exception {
        Properties props = new Properties();
        props.setProperty(AppConfiguration.EXPORT_LTP_CESNET_ENABLE, "true");
        createConfigFile(props, proarcCfg);

        assertTrue(factory.create(createEnvironment()).isLtpCesnetExportEnabled());
    }

    @Test
    public void testLtpCesnetExportCanBeExplicitlyDisabled() throws Exception {
        Properties props = new Properties();
        props.setProperty(AppConfiguration.EXPORT_LTP_CESNET_ENABLE, "false");
        createConfigFile(props, proarcCfg);

        assertFalse(factory.create(createEnvironment()).isLtpCesnetExportEnabled());
    }

    @Test
    public void testDefaultBagitScriptPathDoesNotSelectScriptMode() throws Exception {
        AppConfiguration config = factory.create(createEnvironment());
        CombinedConfiguration combined = (CombinedConfiguration) config.getConfiguration();
        Configuration defaults = combined.getConfiguration(combined.getNumberOfConfigurations() - 1);
        defaults.setProperty(AppConfiguration.EXPORT_BAGIT_SCRIPT_PATH, "default-bagit.sh");

        assertEquals("default-bagit.sh", config.getBagitScriptPath());
        assertEquals("java", config.getBagitMode());
    }

    @Test
    public void testGetConfigHome() throws Exception {
        AppConfiguration config = factory.create(createEnvironment());
        assertNotNull(config);
        assertEquals(confHome, config.getConfigHome());
        assertNull(config.getConfiguration().getString(TEST_PROPERTY_NAME));
        // test internal property
        assertEquals(confHome.toString(), config.getConfiguration().getString(AppConfiguration.PROPERTY_APP_HOME));
    }

    @Test
    public void serverUsagePathsUseConfigHomeAndAllowOverrides() throws Exception {
        AppConfiguration config = factory.create(createEnvironment());
        assertEquals(new File(confHome, "server-usage-actual.json"), config.getServerUsageActualFile());
        assertEquals(new File(confHome, "server-usage-historical.json"), config.getServerUsageHistoricalFile());
        config.getConfiguration().setProperty("statistics.serverUsage.actualFile", "metrics/current.json");
        config.getConfiguration().setProperty("statistics.serverUsage.historicalFile", tempDir.resolve("history.json").toString());
        assertEquals(new File(confHome, "metrics/current.json"), config.getServerUsageActualFile());
        assertEquals(tempDir.resolve("history.json").toFile(), config.getServerUsageHistoricalFile());
    }

    @Test
    public void testGetAllUserHome() throws Exception {
        AppConfiguration config = factory.create(createEnvironment());
        assertNotNull(config);
        File expectedUserFolder = new File(confHome, "users");
        assertEquals(expectedUserFolder, config.getDefaultUsersHome());
        assertTrue(expectedUserFolder.exists());
        assertTrue(expectedUserFolder.isDirectory());
        assertTrue(expectedUserFolder.canRead());
        assertTrue(expectedUserFolder.canWrite());
    }

    @Test
    public void testReadProperty() throws Exception {
        // init proarc.cfg
        final String expectedPropValue = "test-čŇů"; // test UTF-8
        Properties props = new Properties();
        props.put(TEST_PROPERTY_NAME, expectedPropValue);
        createConfigFile(props, proarcCfg);

        AppConfiguration pconfig = factory.create(createEnvironment());

        Configuration config = pconfig.getConfiguration();
        assertEquals(expectedPropValue, config.getString(TEST_PROPERTY_NAME));
        assertEquals(EXPECTED_DEFAULT_VALUE, config.getString(TEST_DEFAULT_PROPERTY_NAME));

        // test reload (like servlet reload)
        final String expectedReloadValue = "reload";
        props.put(TEST_PROPERTY_NAME, expectedReloadValue);
        try (OutputStreamWriter propsOut = new OutputStreamWriter(new FileOutputStream(proarcCfg), StandardCharsets.UTF_8)) {
            props.store(propsOut, null);
        }
        assertTrue(proarcCfg.exists());

        Configuration configNew = waitForReload(expectedReloadValue);
        assertEquals(EXPECTED_DEFAULT_VALUE, configNew.getString(TEST_DEFAULT_PROPERTY_NAME));
    }

    @Test
    public void testReloadOfRunningInstance() throws Exception {
        Properties props = new Properties();
        props.put(TEST_PROPERTY_NAME, "before");
        props.put(TEST_DEFAULT_PROPERTY_NAME, "userOverride");
        createConfigFile(props, proarcCfg);

        // ONE instance, as in the running application
        AppConfiguration pconfig = factory.create(createEnvironment());
        Configuration config = pconfig.getConfiguration();
        assertEquals("before", config.getString(TEST_PROPERTY_NAME));

        props.put(TEST_PROPERTY_NAME, "after");
        createConfigFile(props, proarcCfg);

        long deadline = System.currentTimeMillis() + 15000;
        while (System.currentTimeMillis() < deadline && !"after".equals(config.getString(TEST_PROPERTY_NAME))) {
            Thread.sleep(250);
        }
        assertEquals("after", config.getString(TEST_PROPERTY_NAME));
        // priority of the sources must stay: user cfg overrides bundled defaults
        assertEquals("userOverride", config.getString(TEST_DEFAULT_PROPERTY_NAME));
        assertEquals(confHome.toString(), config.getString(AppConfiguration.PROPERTY_APP_HOME));
    }

    @Test
    public void testOverrideProperty() throws Exception {
        // init proarc.cfg
        Properties props = new Properties();
        final String expPropValue = "overriddenValue";
        props.put(TEST_DEFAULT_PROPERTY_NAME, expPropValue);

        createConfigFile(props, proarcCfg);

        AppConfiguration pconfig = factory.create(createEnvironment());

        Configuration config = pconfig.getConfiguration();
        assertEquals(expPropValue, config.getString(TEST_DEFAULT_PROPERTY_NAME));
    }

    @Test
    public void testGetProfile() throws Exception {
        // init proarc.cfg
        final String expProfileValue = "profileValue";
        final String expDefaultProfileValue = "defaultProfileValue";
        final String importProfileGroup = ImportProfile.PROFILES;

        createConfigFile(new Properties() {{
                             put(importProfileGroup, "profile.ndk");
                             put("profile.ndk.label", "NDK label");
                             put("profile.ndk.description", "NDK description");
                             put("profile.ndk.file", "ndk.cfg");
                             put(ImportProfile.PLAIN_OCR_CHARSET, expDefaultProfileValue);
                         }},
                new File(confHome, AppConfiguration.CONFIG_FILE_NAME));

        File ndkProfileFile = createConfigFile(new Properties() {{
                                                   put(TEST_PROPERTY_NAME, expProfileValue);
                                                   put(ImportProfile.PLAIN_OCR_CHARSET, expProfileValue);
                                               }},
                new File(confHome, "ndk.cfg"));

        AppConfiguration config = factory.create(createEnvironment());

        List<ConfigurationProfile> profiles = config.getProfiles().getProfiles(importProfileGroup);
        assertNotNull(profiles);
        assertEquals("profile.ndk", profiles.get(0).getId());
        assertEquals("NDK label", profiles.get(0).getLabel());
        assertEquals("NDK description", profiles.get(0).getDescription());
        assertEquals(ndkProfileFile, profiles.get(0).getFile());

        assertEquals(expProfileValue, config.getImportConfiguration(profiles.get(0)).getPlainOcrCharset());
        assertEquals(expDefaultProfileValue, config.getImportConfiguration().getPlainOcrCharset());
    }

    @Test
    public void testGetSoundRecordingProfile() throws Exception {
        // init proarc.cfg
        final String expDefaultProfileValue = "defaultProfileValue";
        final String importProfileGroup = ImportProfile.PROFILES;

        createConfigFile(new Properties() {{
                             put(importProfileGroup, "profile.soundrecording_import");
                             put("profile.soundrecording_import.label", "NDK SoundRecording label");
                             put("profile.soundrecording_import.description", "NDK SoundRecording description");
                             put(ImportProfile.PLAIN_OCR_CHARSET, expDefaultProfileValue);
                         }},
                new File(confHome, AppConfiguration.CONFIG_FILE_NAME));

        AppConfiguration config = factory.create(createEnvironment());

        List<ConfigurationProfile> profiles = config.getProfiles().getProfiles(importProfileGroup);
        assertNotNull(profiles);
        assertEquals("profile.soundrecording_import", profiles.get(0).getId());
        assertEquals("NDK SoundRecording label", profiles.get(0).getLabel());
        assertEquals("NDK SoundRecording description", profiles.get(0).getDescription());
        assertEquals(expDefaultProfileValue, config.getImportConfiguration().getPlainOcrCharset());
    }

    private File createConfigFile(Properties props, File configFile) throws IOException {
        File parentFile = configFile.getParentFile();
        if (parentFile != null && !parentFile.exists()) {
            assertTrue(parentFile.mkdirs(), "Cannot create directory: " + parentFile);
        }
        try (OutputStreamWriter propsOut = new OutputStreamWriter(new FileOutputStream(configFile), StandardCharsets.UTF_8)) {
            props.store(propsOut, null);
        }
        assertTrue(configFile.exists());
        return configFile;
    }

    private Map<String, String> createEnvironment() {
        Map<String, String> env = new HashMap<String, String>();
        env.put(AppConfiguration.PROPERTY_APP_HOME, confHome.toString());
        return env;
    }

    private Configuration waitForReload(String expectedReloadValue) throws Exception {
        long deadline = System.currentTimeMillis() + 10000;
        while (System.currentTimeMillis() < deadline) {
            Configuration config = factory.create(createEnvironment()).getConfiguration();
            if (expectedReloadValue.equals(config.getString(TEST_PROPERTY_NAME))) {
                return config;
            }
            Thread.sleep(250);
        }
        Configuration config = factory.create(createEnvironment()).getConfiguration();
        assertEquals(expectedReloadValue, config.getString(TEST_PROPERTY_NAME));
        return config;
    }

}
