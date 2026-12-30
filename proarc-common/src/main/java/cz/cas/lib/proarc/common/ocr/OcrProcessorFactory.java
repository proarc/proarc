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
package cz.cas.lib.proarc.common.ocr;

import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.externalApp.peroOcr.PeroOcrProcessor;
import cz.cas.lib.proarc.common.externalApp.tuzkaOcr.TuzkaOcrProcessor;
import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import java.io.StringWriter;
import java.util.Map;
import org.apache.commons.configuration2.Configuration;

/** Resolves the selected service without changing the meaning of older batches. */
public final class OcrProcessorFactory {

    public static final String PERO = "pero";
    public static final String TUZKA = "tuzka";

    private OcrProcessorFactory() {
    }

    /** Public selection metadata only; credentials and service URLs stay on the server. */
    public static Map<String, String> defaults(ImportProfile profile) {
        String provider = provider(profile, null);
        return TUZKA.equals(provider)
                ? Map.of("ocrProvider", provider, "tuzkaOcrDomain",
                        profile.getOcrGenProcessor(provider).getString("domain", "default"))
                : Map.of("ocrProvider", provider);
    }

    public static String provider(ImportProfile profile, String requested) {
        String value = requested == null || requested.isBlank()
                ? profile.getOcrGenProcessor().getString("type", PERO) : requested;
        if (!PERO.equals(value) && !TUZKA.equals(value)) {
            throw new IllegalArgumentException("Unsupported OCR provider: " + value);
        }
        return value;
    }

    /** Snapshot the effective selection when scheduling, before a batch can run. */
    public static void configure(BatchParams params, ImportProfile profile, String requested, String domain) {
        String provider = provider(profile, requested);
        params.setOcrProvider(provider);
        if (TUZKA.equals(provider)) {
            Configuration configuration = profile.getOcrGenProcessor(provider);
            params.setTuzkaOcrEngine(domain == null || domain.isBlank()
                    ? configuration.getString("domain", "default") : domain);
            // Validate local settings before scheduling a batch; this does not contact the server.
            new TuzkaOcrProcessor(configuration, params.getTuzkaOcrEngine(), null);
        } else if (domain != null && !domain.isBlank()) {
            throw new IllegalArgumentException("tuzkaOcrDomain requires ocrProvider=tuzka");
        }
    }

    public static OcrProcessor create(ImportProfile profile, BatchParams params, StringWriter log) {
        // A missing provider on a persisted batch always means the original PERO service.
        String provider = params == null ? provider(profile, null)
                : params.getOcrProvider() == null ? PERO : provider(profile, params.getOcrProvider());
        Configuration configuration = profile.getOcrGenProcessor(provider);
        if (TUZKA.equals(provider)) {
            return new TuzkaOcrProcessor(configuration, params == null ? null : params.getTuzkaOcrEngine(), log);
        }
        return new PeroOcrProcessor(configuration, params == null ? null : params.getPeroOcrEngine(), log);
    }
}
