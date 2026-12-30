package cz.cas.lib.proarc.common.externalApp.tuzkaOcr;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;
import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.config.AppConfigurationFactory;
import cz.cas.lib.proarc.common.dao.Batch;
import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.ocr.OcrProcessorFactory;
import cz.cas.lib.proarc.common.process.external.OcrProcess;
import cz.cas.lib.proarc.common.process.imports.GeneratorAltoOcr;
import cz.cas.lib.proarc.common.process.imports.ImportProcess;
import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import java.io.IOException;
import java.io.StringWriter;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicInteger;
import org.apache.commons.configuration2.BaseConfiguration;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import static org.junit.jupiter.api.Assertions.*;

class TuzkaOcrProcessorTest {

    private static final String ALTO = """
            <?xml version="1.0" encoding="UTF-8"?>
            <alto xmlns="http://www.loc.gov/standards/alto/ns-v4#">
              <Description><MeasurementUnit>pixel</MeasurementUnit>
                <sourceImageInformation><fileName>page.jpg</fileName></sourceImageInformation>
              </Description>
              <Layout><Page ID="p1" PHYSICAL_IMG_NR="1"/></Layout>
            </alto>
            """;
    private static final String TEXT = "Příliš žluťoučký kůň\n";

    @TempDir
    Path directory;

    @Test
    void submitsNativeMultipartPollsAndDownloadsBothFormatsWithKey() throws Exception {
        try (Service service = new Service()) {
            service.states.addAll(List.of("queued", "running", "done"));
            service.pendingDownloads.set(1);
            StringWriter log = new StringWriter();
            var processor = new TuzkaOcrProcessor(service.configuration(), "handwritten", log);
            assertTrue(processor.process(image().toString(), text().toString(), alto().toString()));
            assertEquals(TEXT, Files.readString(text()));
            assertEquals(ALTO, Files.readString(alto()));
            assertTrue(service.multipart.contains("name=\"image\""));
            assertTrue(service.multipart.contains("handwritten"));
            assertTrue(service.multipart.contains("multi"));
            assertTrue(service.multipart.contains("ndk"));
            assertTrue(service.paths.contains("/api/v1/result/job-1?which=alto"));
            assertTrue(service.paths.contains("/api/v1/result/job-1?which=txt"));
            assertEquals(1, service.submissions.get());
            assertTrue(service.keys.stream().allMatch("secret"::equals));
            assertTrue(service.paths.stream().allMatch(path -> path.startsWith("/api/v1/")));
            assertTrue(log.toString().contains("job-1"));
            assertFalse(log.toString().contains("secret"));
        }
    }

    @Test
    void retriesQueueFullWithoutCreatingAnExtraAcceptedJob() throws Exception {
        try (Service service = new Service()) {
            service.fullQueue.set(1);
            new TuzkaOcrProcessor(service.configuration(), null, null)
                    .process(image().toString(), text().toString(), alto().toString());
            assertEquals(2, service.submissions.get());
            assertEquals(TEXT, Files.readString(text()));
        }
    }

    @Test
    void processingFailureIsReportedWithoutDownloading() throws Exception {
        try (Service service = new Service()) {
            service.states.add("failed");
            IOException ex = assertThrows(IOException.class, () -> new TuzkaOcrProcessor(service.configuration(), null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertTrue(ex.getMessage().contains("decode error"));
            assertFalse(service.paths.stream().anyMatch(path -> path.contains("/result/")));
            assertFalse(Files.exists(text()));
        }
    }

    @Test
    void authenticationFailureIsNotRetried() throws Exception {
        try (Service service = new Service()) {
            service.submitCode = 401;
            IOException ex = assertThrows(IOException.class, () -> new TuzkaOcrProcessor(service.configuration(), null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertTrue(ex.getMessage().contains("HTTP 401"));
            assertEquals(1, service.submissions.get());
        }
    }

    @Test
    void unknownJobIsNotResubmitted() throws Exception {
        try (Service service = new Service()) {
            service.statusCode = 404;
            assertThrows(IOException.class, () -> new TuzkaOcrProcessor(service.configuration(), null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertEquals(1, service.submissions.get());
        }
    }

    @Test
    void rejectsUnknownStatus() throws Exception {
        try (Service service = new Service()) {
            service.defaultState = "success"; // The legacy status must not be accepted by the native client.
            IOException ex = assertThrows(IOException.class, () -> new TuzkaOcrProcessor(service.configuration(), null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertTrue(ex.getMessage().contains("Unknown Tuzka OCR status"));
        }
    }

    @Test
    void httpTimeoutStopsAnUnresponsiveStatusRequest() throws Exception {
        try (Service service = new Service()) {
            service.statusDelay = 300;
            BaseConfiguration config = service.configuration();
            config.setProperty("httpTimeout", 50);
            assertThrows(IOException.class, () -> new TuzkaOcrProcessor(config, null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertEquals(1, service.submissions.get());
        }
    }

    @Test
    void interruptedCallerDoesNotSubmitJobAndKeepsInterruptFlag() throws Exception {
        try (Service service = new Service()) {
            Path image = image();
            Thread.currentThread().interrupt();
            try {
                assertThrows(IOException.class, () -> new TuzkaOcrProcessor(service.configuration(), null, null)
                        .process(image.toString(), text().toString(), alto().toString()));
                assertTrue(Thread.currentThread().isInterrupted());
                assertEquals(0, service.submissions.get());
            } finally {
                Thread.interrupted();
            }
        }
    }

    @Test
    void generatesFolderUsingConfiguredSuffixes() throws Exception {
        try (Service service = new Service()) {
            Path home = Files.createDirectory(directory.resolve("config"));
            Files.writeString(home.resolve("proarc.cfg"), """
                    import.ocr_generator.processor=tuzka
                    processor.tuzka.type=tuzka
                    processor.tuzka.url=http://127.0.0.1:%d
                    processor.tuzka.key=secret
                    import.text_ocr.file.suffix=.txt
                    import.alto.file.suffix=.xml
                    """.formatted(service.server.getAddress().getPort()));
            HashMap<String, String> environment = new HashMap<>();
            environment.put(AppConfiguration.PROPERTY_APP_HOME, home.toString());
            AppConfiguration config = AppConfigurationFactory.getInstance().create(environment);
            image();
            BatchParams params = new BatchParams();
            OcrProcessorFactory.configure(params, config.getImportConfiguration(), null, "handwritten");
            var result = new OcrProcess(config, null).generateAlto(null, directory.toFile(), params);
            assertNull(result.getException());
            assertEquals(TEXT, Files.readString(directory.resolve("page.txt")));
            assertEquals(ALTO, Files.readString(directory.resolve("page.xml")));
        }
    }

    @Test
    void timesOutWhileQueued() throws Exception {
        try (Service service = new Service()) {
            service.defaultState = "queued";
            BaseConfiguration config = service.configuration();
            config.setProperty("timeout", 120);
            assertThrows(IOException.class, () -> new TuzkaOcrProcessor(config, null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertEquals(1, service.submissions.get());
            assertFalse(Files.exists(text()));
        }
    }

    @Test
    void failedSecondDownloadKeepsPreviousOutputsAndCleansTemporaryFiles() throws Exception {
        try (Service service = new Service()) {
            service.textCode = 404;
            Files.writeString(text(), "old text");
            Files.writeString(alto(), "old alto");
            assertThrows(IOException.class, () -> new TuzkaOcrProcessor(service.configuration(), null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertEquals("old text", Files.readString(text()));
            assertEquals("old alto", Files.readString(alto()));
            try (var files = Files.list(directory)) {
                assertFalse(files.anyMatch(path -> path.getFileName().toString().startsWith(".tuzka-")));
            }
        }
    }

    @Test
    void rejectsInvalidAltoBeforePublishingResults() throws Exception {
        try (Service service = new Service()) {
            service.alto = "<html>service unavailable</html>";
            assertThrows(IOException.class, () -> new TuzkaOcrProcessor(service.configuration(), null, null)
                    .process(image().toString(), text().toString(), alto().toString()));
            assertFalse(Files.exists(text()));
            assertFalse(Files.exists(alto()));
        }
    }

    @Test
    void acceptsApiBaseUrlAndListsCustomDomains() throws Exception {
        try (Service service = new Service()) {
            BaseConfiguration config = service.configuration();
            config.setProperty("url", config.getString("url") + "/api/v1/");
            assertEquals(List.of("default", "handwritten", "custom-pack"),
                    new TuzkaOcrProcessor(config, null, null).getDomains());
        }
    }

    @Test
    void importsUsingBatchDomainAndNamesOutputsAfterSourceTiff() throws Exception {
        try (Service service = new Service()) {
            BaseConfiguration config = new BaseConfiguration();
            config.setProperty(ImportProfile.OCR_GEN_PROCESSOR, "pero");
            service.configuration().getKeys().forEachRemaining(key ->
                    config.setProperty("processor.tuzka." + key, service.configuration().getProperty(key)));
            ImportProfile profile = new ImportProfile(config);
            BatchParams params = new BatchParams();
            OcrProcessorFactory.configure(params, profile, "tuzka", "custom-pack");
            Batch batch = new Batch();
            batch.setParamsFromObject(params);
            assertEquals("tuzka", batch.getParamsAsObject().getOcrProvider());
            assertEquals("custom-pack", batch.getParamsAsObject().getTuzkaOcrEngine());
            ImportProcess.ImportOptions options = new ImportProcess.ImportOptions(
                    directory.toFile(), null, null, false, false, null, profile, null);
            options.setBatch(batch);
            var outputs = GeneratorAltoOcr.generateOcrAndAlto(image().toFile(), directory.resolve("source.tif").toFile(), options);
            assertEquals(directory.resolve("source.ocr.txt").toFile(), outputs[0]);
            assertEquals(directory.resolve("source.ocr.xml").toFile(), outputs[1]);
            assertEquals(TEXT, Files.readString(outputs[0].toPath()));
            assertTrue(service.multipart.contains("custom-pack"));
            GeneratorAltoOcr.generateOcrAndAlto(image().toFile(), directory.resolve("source.tif").toFile(), options);
            assertEquals(1, service.submissions.get());
        }
    }

    private Path image() throws IOException {
        Path image = directory.resolve("page.jpg");
        Files.writeString(image, "image bytes");
        return image;
    }

    private Path text() { return directory.resolve("page.ocr.txt"); }
    private Path alto() { return directory.resolve("page.ocr.xml"); }

    private static final class Service implements AutoCloseable {
        final HttpServer server;
        final List<String> paths = new CopyOnWriteArrayList<>();
        final List<String> keys = new CopyOnWriteArrayList<>();
        final List<String> states = new ArrayList<>();
        final AtomicInteger submissions = new AtomicInteger();
        final AtomicInteger fullQueue = new AtomicInteger();
        final AtomicInteger pendingDownloads = new AtomicInteger();
        volatile String multipart;
        volatile String defaultState = "done";
        volatile String alto = ALTO;
        volatile int textCode = 200;
        volatile int statusCode = 200;
        volatile int submitCode = 202;
        volatile long statusDelay;

        Service() throws IOException {
            server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
            server.createContext("/", this::handle);
            server.start();
        }

        BaseConfiguration configuration() {
            BaseConfiguration config = new BaseConfiguration();
            config.setProperty("url", "http://127.0.0.1:" + server.getAddress().getPort());
            config.setProperty("key", "secret");
            config.setProperty("timeout", 10_000);
            config.setProperty("pollInterval", 1);
            return config;
        }

        private void handle(HttpExchange exchange) throws IOException {
            String path = exchange.getRequestURI().toString();
            paths.add(path);
            keys.add(exchange.getRequestHeaders().getFirst("X-API-Key"));
            String body;
            int code = 200;
            if (path.equals("/api/v1/process")) {
                multipart = new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8);
                submissions.incrementAndGet();
                code = fullQueue.getAndDecrement() > 0 ? 503 : submitCode;
                exchange.getResponseHeaders().set("Retry-After", "0");
                body = "{\"job_id\":\"job-1\",\"status\":\"queued\"}";
            } else if (path.equals("/api/v1/status/job-1")) {
                try {
                    Thread.sleep(statusDelay);
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                }
                String state = states.isEmpty() ? defaultState : states.removeFirst();
                code = statusCode;
                body = "{\"status\":\"" + state + "\",\"error\":\"decode error\"}";
            } else if (path.startsWith("/api/v1/result/job-1?which=")) {
                boolean text = path.endsWith("=txt");
                body = text ? TEXT : alto;
                code = text ? textCode : 200;
                if (pendingDownloads.getAndDecrement() > 0) code = 202;
            } else if (path.equals("/api/v1/models")) {
                body = "{\"selectable_via_domain\":[\"default\",\"handwritten\",\"custom-pack\"]}";
            } else {
                code = 404;
                body = "unexpected endpoint";
            }
            byte[] bytes = body.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(code, bytes.length);
            exchange.getResponseBody().write(bytes);
            exchange.close();
        }

        @Override public void close() { server.stop(0); }
    }
}
