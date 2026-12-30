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
package cz.cas.lib.proarc.common.externalApp.tuzkaOcr;

import cz.cas.lib.proarc.common.ocr.AltoDatastream;
import cz.cas.lib.proarc.common.ocr.OcrProcessor;
import java.io.IOException;
import java.io.InputStream;
import java.io.InterruptedIOException;
import java.io.StringWriter;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.logging.Logger;
import org.apache.commons.configuration2.Configuration;
import org.apache.http.client.config.RequestConfig;
import org.apache.http.client.methods.CloseableHttpResponse;
import org.apache.http.client.methods.HttpGet;
import org.apache.http.client.methods.HttpPost;
import org.apache.http.client.methods.HttpRequestBase;
import org.apache.http.entity.ContentType;
import org.apache.http.entity.mime.MultipartEntityBuilder;
import org.apache.http.impl.client.CloseableHttpClient;
import org.apache.http.impl.client.HttpClients;
import org.apache.http.util.EntityUtils;
import org.json.JSONArray;
import org.json.JSONException;
import org.json.JSONObject;
import org.xml.sax.SAXException;

/** Client for TuzkaOCR's native /api/v1 API. No legacy endpoints are used. */
public final class TuzkaOcrProcessor implements OcrProcessor {

    private static final Logger LOG = Logger.getLogger(TuzkaOcrProcessor.class.getName());
    private static final ScheduledExecutorService DEADLINES = deadlines();
    private final String baseUrl;
    private final String apiKey;
    private final String domain;
    private final long timeout;
    private final long pollInterval;
    private final int httpTimeout;
    private final StringWriter log;

    private static ScheduledExecutorService deadlines() {
        ScheduledThreadPoolExecutor executor = new ScheduledThreadPoolExecutor(1, task -> {
            Thread thread = new Thread(task, "tuzka-ocr-timeouts");
            thread.setDaemon(true);
            return thread;
        });
        executor.setRemoveOnCancelPolicy(true);
        executor.setKeepAliveTime(1, TimeUnit.MINUTES);
        executor.allowCoreThreadTimeOut(true);
        return executor;
    }

    public TuzkaOcrProcessor(Configuration config, String domain, StringWriter log) {
        String url = config.getString("url", "").replaceAll("/+$", "");
        URI uri = URI.create(url);
        if (!("http".equalsIgnoreCase(uri.getScheme()) || "https".equalsIgnoreCase(uri.getScheme()))
                || uri.getHost() == null || uri.getQuery() != null || uri.getFragment() != null
                || uri.getUserInfo() != null) {
            throw new IllegalArgumentException("Tuzka OCR requires an HTTP(S) server URL without credentials, query or fragment");
        }
        this.baseUrl = url.endsWith("/api/v1") ? url : url + "/api/v1";
        this.apiKey = config.getString("key");
        this.domain = domain == null || domain.isBlank() ? config.getString("domain", "default") : domain;
        this.timeout = positive(config, "timeout", 600_000);
        this.pollInterval = positive(config, "pollInterval", 2_000);
        this.httpTimeout = (int) Math.min(Integer.MAX_VALUE, positive(config, "httpTimeout", 30_000));
        this.log = log;
    }

    private static long positive(Configuration config, String name, long fallback) {
        long value = config.getLong(name, fallback);
        if (value <= 0 || value > TimeUnit.DAYS.toMillis(365)) {
            throw new IllegalArgumentException("Invalid Tuzka OCR " + name + ": " + value);
        }
        return value;
    }

    private CloseableHttpClient client() {
        // A POST must never be resubmitted automatically after an ambiguous network failure.
        return HttpClients.custom().disableAutomaticRetries().disableRedirectHandling().build();
    }

    @Override
    public boolean process(String imagePath, String txtPath, String altoPath) throws IOException {
        long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(timeout);
        Path text = Path.of(txtPath).toAbsolutePath();
        Path alto = Path.of(altoPath).toAbsolutePath();
        if (text.equals(alto) || text.equals(Path.of(imagePath).toAbsolutePath())
                || alto.equals(Path.of(imagePath).toAbsolutePath())) {
            throw new IOException("OCR input and output files must have distinct paths");
        }
        Path tempText = null;
        Path tempAlto = null;
        try (CloseableHttpClient client = client()) {
            HttpPost submit = new HttpPost(baseUrl + "/process");
            submit.setEntity(MultipartEntityBuilder.create()
                    .addBinaryBody("image", Path.of(imagePath).toFile(), ContentType.APPLICATION_OCTET_STREAM,
                            Path.of(imagePath).getFileName().toString())
                    .addTextBody("domain", domain, ContentType.TEXT_PLAIN.withCharset(StandardCharsets.UTF_8))
                    .addTextBody("fmt", "multi")
                    .addTextBody("alto_profile", "ndk").build());
            String jobId = json(client, submit, deadline).getString("job_id");
            if (!jobId.matches("[A-Za-z0-9_-]+")) {
                throw new IOException("Tuzka OCR returned an invalid job_id");
            }
            message("Tuzka OCR job " + jobId + " submitted (domain=" + domain + ")");
            while (true) {
                JSONObject status = json(client, new HttpGet(baseUrl + "/status/" + jobId), deadline);
                switch (status.getString("status")) {
                    case "done":
                        break;
                    case "failed":
                        throw new IOException("Tuzka OCR job " + jobId + " failed: " + status.optString("error"));
                    case "queued":
                    case "running":
                        pause(pollInterval, deadline);
                        continue;
                    default:
                        throw new IOException("Unknown Tuzka OCR status for job " + jobId + ": " + status.optString("status"));
                }
                break;
            }
            tempText = Files.createTempFile(text.getParent(), ".tuzka-", ".txt");
            tempAlto = Files.createTempFile(alto.getParent(), ".tuzka-", ".xml");
            download(client, jobId, "alto", tempAlto, deadline);
            download(client, jobId, "txt", tempText, deadline);
            AltoDatastream.validateAlto(tempAlto.toUri());
            remaining(deadline);
            // Both downloads and ALTO validation must succeed before exposing either output.
            Files.move(tempAlto, alto, StandardCopyOption.REPLACE_EXISTING);
            Files.move(tempText, text, StandardCopyOption.REPLACE_EXISTING);
            message("Tuzka OCR job " + jobId + " completed");
            return true;
        } catch (JSONException | SAXException ex) {
            throw failure(new IOException("Invalid Tuzka OCR response: " + ex.getMessage(), ex));
        } catch (IOException ex) {
            throw failure(ex);
        } finally {
            if (tempText != null) Files.deleteIfExists(tempText);
            if (tempAlto != null) Files.deleteIfExists(tempAlto);
        }
    }

    /** Returns domain IDs including custom server-side packs. */
    public List<String> getDomains() throws IOException {
        try (CloseableHttpClient client = client()) {
            JSONObject models = json(client, new HttpGet(baseUrl + "/models"),
                    System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(timeout));
            JSONArray values = models.getJSONArray("selectable_via_domain");
            List<String> result = new ArrayList<>();
            for (int i = 0; i < values.length(); i++) result.add(values.getString(i));
            return result;
        } catch (JSONException ex) {
            throw new IOException("Invalid Tuzka OCR models response", ex);
        }
    }

    private JSONObject json(CloseableHttpClient client, HttpRequestBase request, long deadline) throws IOException, JSONException {
        while (true) {
            prepare(request, deadline);
            long retry;
            try (RequestDeadline ignored = abortAtDeadline(request, deadline);
                 CloseableHttpResponse response = client.execute(request)) {
                int code = response.getStatusLine().getStatusCode();
                if (code != 503) {
                    if (code != 200 && code != 202) throw httpError(response);
                    return new JSONObject(EntityUtils.toString(response.getEntity(), StandardCharsets.UTF_8));
                }
                retry = retryAfter(response);
            }
            // 503 is the documented queue-full rejection; the job was not accepted.
            pause(retry, deadline);
        }
    }

    private void download(CloseableHttpClient client, String jobId, String format, Path target, long deadline) throws IOException {
        while (true) {
            HttpGet request = new HttpGet(baseUrl + "/result/" + jobId + "?which=" + format);
            prepare(request, deadline);
            long retry = pollInterval;
            try (RequestDeadline ignored = abortAtDeadline(request, deadline);
                 CloseableHttpResponse response = client.execute(request)) {
                int code = response.getStatusLine().getStatusCode();
                if (code == 200) {
                    try (InputStream input = response.getEntity().getContent();
                         var output = Files.newOutputStream(target)) {
                        byte[] buffer = new byte[8192];
                        int size;
                        while ((size = input.read(buffer)) != -1) {
                            remaining(deadline);
                            output.write(buffer, 0, size);
                        }
                    }
                    return;
                }
                if (code == 503) retry = retryAfter(response);
                else if (code != 202) throw httpError(response);
            }
            pause(retry, deadline);
        }
    }

    private void prepare(HttpRequestBase request, long deadline) throws IOException {
        int limit = (int) Math.min(httpTimeout, remaining(deadline));
        request.setConfig(RequestConfig.custom().setConnectTimeout(limit)
                .setConnectionRequestTimeout(limit).setSocketTimeout(limit).build());
        if (apiKey != null && !apiKey.isBlank()) request.setHeader("X-API-Key", apiKey);
    }

    private RequestDeadline abortAtDeadline(HttpRequestBase request, long deadline) throws IOException {
        return new RequestDeadline(DEADLINES.schedule(request::abort, remaining(deadline), TimeUnit.MILLISECONDS));
    }

    private record RequestDeadline(ScheduledFuture<?> task) implements AutoCloseable {
        @Override
        public void close() {
            task.cancel(false);
        }
    }

    private long remaining(long deadline) throws InterruptedIOException {
        if (Thread.currentThread().isInterrupted()) throw new InterruptedIOException("Tuzka OCR interrupted");
        long nanos = deadline - System.nanoTime();
        if (nanos <= 0) throw new InterruptedIOException("Tuzka OCR timed out after " + timeout + " ms");
        return Math.max(1, TimeUnit.NANOSECONDS.toMillis(nanos));
    }

    private void pause(long millis, long deadline) throws IOException {
        try {
            Thread.sleep(Math.min(millis, remaining(deadline)));
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            throw new InterruptedIOException("Tuzka OCR interrupted");
        }
        remaining(deadline);
    }

    private long retryAfter(CloseableHttpResponse response) {
        try {
            long seconds = Long.parseLong(response.getFirstHeader("Retry-After").getValue());
            return seconds >= 0 && seconds <= 86400 ? Math.max(1, seconds * 1000) : pollInterval;
        } catch (NullPointerException | NumberFormatException ex) {
            return pollInterval;
        }
    }

    private IOException httpError(CloseableHttpResponse response) throws IOException {
        return new IOException("Tuzka OCR HTTP " + response.getStatusLine().getStatusCode()
                + ": " + (response.getEntity() == null ? "" : EntityUtils.toString(response.getEntity(), StandardCharsets.UTF_8)));
    }

    private IOException failure(IOException ex) {
        message(ex.getMessage());
        return ex;
    }

    private void message(String message) {
        LOG.info(message);
        if (log != null) log.append(message).append(System.lineSeparator());
    }
}
