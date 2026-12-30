/*
 * Copyright (C) 2024 Lukas Sykora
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
package cz.cas.lib.proarc.common.process.external;

import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfiguration;
import java.io.File;
import java.io.IOException;
import java.util.List;

/** Compatibility entry point for callers requesting PERO explicitly. */
@Deprecated
public class PeroProcess extends OcrProcess {

    public PeroProcess(AppConfiguration config, AkubraConfiguration akubraConfiguration) throws IOException {
        super(config, akubraConfiguration);
    }

    public Result generateAlto(List<String> pids, File folder, Integer peroOcrEngine) {
        BatchParams params = new BatchParams();
        params.setOcrProvider("pero");
        params.setPeroOcrEngine(peroOcrEngine);
        return super.generateAlto(pids, folder, params);
    }
}
