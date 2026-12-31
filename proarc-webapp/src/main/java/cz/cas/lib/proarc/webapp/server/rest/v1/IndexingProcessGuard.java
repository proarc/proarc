package cz.cas.lib.proarc.webapp.server.rest.v1;

import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import java.io.IOException;
import java.util.concurrent.atomic.AtomicBoolean;
import org.apache.solr.client.solrj.SolrServerException;

/** Prevents overlapping full-index operations within this application instance. */
final class IndexingProcessGuard {

    private final AtomicBoolean running = new AtomicBoolean();

    <T> ProArcResponse<T> run(Operation<T> operation) throws IOException, SolrServerException {
        if (!running.compareAndSet(false, true)) {
            return ProArcResponse.asError("Proces indexace již běží. Počkejte na jeho dokončení.");
        }
        try {
            return operation.run();
        } finally {
            running.set(false);
        }
    }

    @FunctionalInterface
    interface Operation<T> {
        ProArcResponse<T> run() throws IOException, SolrServerException;
    }
}
