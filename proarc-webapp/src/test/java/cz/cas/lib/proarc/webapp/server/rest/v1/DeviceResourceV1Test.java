package cz.cas.lib.proarc.webapp.server.rest.v1;

import com.fasterxml.jackson.databind.MapperFeature;
import cz.cas.lib.proarc.common.json.JsonUtils;
import cz.cas.lib.proarc.common.device.Device;
import cz.cas.lib.proarc.mix.CaptureDeviceType;
import cz.cas.lib.proarc.mix.CameraSensorType;
import cz.cas.lib.proarc.mix.ScannerSensorType;
import cz.cas.lib.proarc.mix.OpticalResolutionUnitType;
import cz.cas.lib.proarc.mix.ImageCaptureMetadataType;
import cz.cas.lib.proarc.mix.Mix;
import cz.cas.lib.proarc.webapp.server.rest.JacksonProvider;
import java.math.BigInteger;
import org.junit.Before;
import org.junit.Test;
import static org.junit.Assert.*;

public class DeviceResourceV1Test {

    @Before
    public void configureMapper() {
        new JacksonProvider();
    }

    @Test
    public void readsClient2417Description() throws Exception {
        String description = "{\"imageCaptureMetadata\":{"
                + "\"generalCaptureInformation\":{\"imageProducer\":[{\"value\":\"Producer\"}],"
                + "\"captureDevice\":{\"value\":\"DIGITAL_STILL_CAMERA\"}},"
                + "\"scannerCapture\":{\"scannerManufacturer\":{\"value\":\"Scanner\"},"
                + "\"scannerModel\":{\"scannerModelName\":{\"value\":\"Model\"}},"
                + "\"maximumOpticalResolution\":{\"xopticalResolution\":{\"value\":600},"
                + "\"yopticalResolution\":{\"value\":300},\"opticalResolutionUnit\":{\"value\":\"IN\"}},"
                + "\"scannerSensor\":{\"value\":\"COLOR_TRI_LINEAR\"},"
                + "\"scanningSystemSoftware\":{\"scanningSoftwareName\":{\"value\":\"Software\"}}},"
                + "\"digitalCameraCapture\":{\"digitalCameraManufacturer\":{\"value\":\"Camera\"},"
                + "\"digitalCameraModel\":{\"digitalCameraModelName\":{\"value\":\"Camera model\"}},"
                + "\"cameraSensor\":{\"value\":\"ONE_CHIP_COLOR_AREA\"}}}}";
        // Creation and editing use the same metadata reader.
        Device device = new Device();
        DeviceResourceV1.readDeviceMetadata(device, description, null);
        ImageCaptureMetadataType capture = device.getDescription().getImageCaptureMetadata();
        assertNotNull(capture);
        assertEquals("Producer", capture.getGeneralCaptureInformation().getImageProducer().get(0).getValue());
        assertEquals(CaptureDeviceType.DIGITAL_STILL_CAMERA, capture.getGeneralCaptureInformation().getCaptureDevice().getValue());
        assertEquals("Scanner", capture.getScannerCapture().getScannerManufacturer().getValue());
        assertEquals("Model", capture.getScannerCapture().getScannerModel().getScannerModelName().getValue());
        assertEquals(BigInteger.valueOf(600), capture.getScannerCapture().getMaximumOpticalResolution().getXOpticalResolution().getValue());
        assertEquals(BigInteger.valueOf(300), capture.getScannerCapture().getMaximumOpticalResolution().getYOpticalResolution().getValue());
        assertEquals(OpticalResolutionUnitType.IN, capture.getScannerCapture().getMaximumOpticalResolution().getOpticalResolutionUnit().getValue());
        assertEquals(ScannerSensorType.COLOR_TRI_LINEAR, capture.getScannerCapture().getScannerSensor().getValue());
        assertEquals("Software", capture.getScannerCapture().getScanningSystemSoftware().getScanningSoftwareName().getValue());
        assertEquals("Camera", capture.getDigitalCameraCapture().getDigitalCameraManufacturer().getValue());
        assertEquals("Camera model", capture.getDigitalCameraCapture().getDigitalCameraModel().getDigitalCameraModelName().getValue());
        assertEquals(CameraSensorType.ONE_CHIP_COLOR_AREA, capture.getDigitalCameraCapture().getCameraSensor().getValue());
        assertFalse(JsonUtils.defaultObjectMapper().isEnabled(MapperFeature.ACCEPT_CASE_INSENSITIVE_PROPERTIES));
    }

    @Test
    public void permitsCreationWithoutMetadata() throws Exception {
        Device device = new Device();
        DeviceResourceV1.readDeviceMetadata(device, null, null);
        assertNull(device.getDescription());
        assertNull(device.getAudioDescription());
    }

    @Test
    public void readsLegacyDescription() throws Exception {
        Mix mix = DeviceResourceV1.parseDescription("{\"ImageCaptureMetadata\":{\"ScannerCapture\":{"
                + "\"scannerManufacturer\":{\"value\":\"Legacy scanner\"}}}}");
        assertEquals("Legacy scanner", mix.getImageCaptureMetadata().getScannerCapture().getScannerManufacturer().getValue());
    }

    @Test
    public void readsLegacyEnumValues() throws Exception {
        Mix mix = DeviceResourceV1.parseDescription("{\"ImageCaptureMetadata\":{"
                + "\"GeneralCaptureInformation\":{\"captureDevice\":{\"value\":\"digital still camera\"}},"
                + "\"ScannerCapture\":{\"scannerSensor\":{\"value\":\"" + ScannerSensorType.COLOR_TRI_LINEAR.value() + "\"},"
                + "\"MaximumOpticalResolution\":{\"opticalResolutionUnit\":{\"value\":\"in.\"}}},"
                + "\"DigitalCameraCapture\":{\"cameraSensor\":{\"value\":\"" + CameraSensorType.ONE_CHIP_COLOR_AREA.value() + "\"}}}}");
        ImageCaptureMetadataType capture = mix.getImageCaptureMetadata();
        assertEquals(CaptureDeviceType.DIGITAL_STILL_CAMERA, capture.getGeneralCaptureInformation().getCaptureDevice().getValue());
        assertEquals(ScannerSensorType.COLOR_TRI_LINEAR, capture.getScannerCapture().getScannerSensor().getValue());
        assertEquals(OpticalResolutionUnitType.IN, capture.getScannerCapture().getMaximumOpticalResolution().getOpticalResolutionUnit().getValue());
        assertEquals(CameraSensorType.ONE_CHIP_COLOR_AREA, capture.getDigitalCameraCapture().getCameraSensor().getValue());
    }

    @Test(expected = com.fasterxml.jackson.databind.JsonMappingException.class)
    public void rejectsUnknownEnumValue() throws Exception {
        DeviceResourceV1.parseDescription("{\"imageCaptureMetadata\":{\"generalCaptureInformation\":{"
                + "\"captureDevice\":{\"value\":\"INVALID_DEVICE\"}}}}");
    }

    @Test
    public void removesEmptyClientFields() throws Exception {
        Mix mix = DeviceResourceV1.parseDescription("{\"imageCaptureMetadata\":{"
                + "\"generalCaptureInformation\":{\"imageProducer\":[{\"value\":\" \"}],\"captureDevice\":{\"value\":null}},"
                + "\"scannerCapture\":{},\"digitalCameraCapture\":{\"cameraSensor\":{}}}}");
        assertNull(mix.getImageCaptureMetadata());
    }
}
