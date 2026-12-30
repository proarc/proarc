package cz.cas.lib.proarc.common.ocr;

import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.externalApp.peroOcr.PeroOcrProcessor;
import cz.cas.lib.proarc.common.externalApp.tuzkaOcr.TuzkaOcrProcessor;
import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import org.apache.commons.configuration2.BaseConfiguration;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

class OcrProcessorFactoryTest {

    @Test
    void exposesConfiguredDomainWithoutCredentialsOrServerAddress() {
        assertEquals(java.util.Map.of("ocrProvider", "tuzka", "tuzkaOcrDomain", "handwritten"),
                OcrProcessorFactory.defaults(profile()));
    }

    @Test
    void defaultsRemainCompatibleWithPeroConfiguration() {
        assertEquals(java.util.Map.of("ocrProvider", "pero"),
                OcrProcessorFactory.defaults(new ImportProfile(new BaseConfiguration())));
    }

    @Test
    void dedicatedGenerationProfileAlwaysOffersOcrSelection() {
        assertTrue(new ImportProfile(new BaseConfiguration(), "profile.generate").isOcrGenerationEnabled());
        assertFalse(new ImportProfile(new BaseConfiguration()).isOcrGenerationEnabled());
    }

    @Test
    void oldBatchRemainsOnPeroWhenDefaultChangesToTuzka() {
        assertInstanceOf(PeroOcrProcessor.class, OcrProcessorFactory.create(profile(), new BatchParams(), null));
        assertInstanceOf(TuzkaOcrProcessor.class, OcrProcessorFactory.create(profile(), null, null));
    }

    @Test
    void snapshotsDefaultProviderAndDomainForNewBatches() {
        BatchParams params = new BatchParams();
        OcrProcessorFactory.configure(params, profile(), null, null);
        assertEquals("tuzka", params.getOcrProvider());
        assertEquals("handwritten", params.getTuzkaOcrEngine());
    }

    @Test
    void rejectsUnknownProviderAndDomainForPero() {
        assertThrows(IllegalArgumentException.class,
                () -> OcrProcessorFactory.configure(new BatchParams(), profile(), "typo", null));
        assertThrows(IllegalArgumentException.class,
                () -> OcrProcessorFactory.configure(new BatchParams(), profile(), "pero", "handwritten"));
    }

    private ImportProfile profile() {
        BaseConfiguration config = new BaseConfiguration();
        config.setProperty(ImportProfile.OCR_GEN_PROCESSOR, "custom-tuzka-instance");
        config.setProperty("processor.custom-tuzka-instance.type", "tuzka");
        config.setProperty("processor.custom-tuzka-instance.url", "http://localhost:8000");
        config.setProperty("processor.custom-tuzka-instance.domain", "handwritten");
        return new ImportProfile(config);
    }
}
