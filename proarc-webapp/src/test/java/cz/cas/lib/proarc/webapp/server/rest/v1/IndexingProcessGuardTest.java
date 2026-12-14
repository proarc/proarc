package cz.cas.lib.proarc.webapp.server.rest.v1;

import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import java.io.IOException;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

class IndexingProcessGuardTest {

    @Test
    void rejectsConcurrentRequestsWithoutStartingTheirOperations() throws Exception {
        IndexingProcessGuard guard = new IndexingProcessGuard();
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch finish = new CountDownLatch(1);
        var executor = Executors.newSingleThreadExecutor();
        try {
            var first = executor.submit(() -> guard.run(() -> {
                started.countDown();
                try {
                    if (!finish.await(10, TimeUnit.SECONDS)) {
                        throw new IOException("Timed out waiting to finish indexing");
                    }
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                    throw new IOException(ex);
                }
                return new ProArcResponse<>();
            }));
            assertTrue(started.await(5, TimeUnit.SECONDS));
            for (int i = 0; i < 2; i++) {
                var rejected = guard.run(() -> {
                    fail("A rejected request must not create a batch or start indexing");
                    return new ProArcResponse<>();
                });
                assertEquals(ProArcResponse.STATUS_FAILURE, rejected.getStatus());
                assertEquals("Proces indexace již běží. Počkejte na jeho dokončení.",
                        rejected.getErrorMessage());
            }
            assertFalse(first.isDone());
            finish.countDown();
            assertEquals(ProArcResponse.STATUS_SUCCESS, first.get(5, TimeUnit.SECONDS).getStatus());
            assertEquals(ProArcResponse.STATUS_SUCCESS,
                    guard.run(() -> new ProArcResponse<>()).getStatus());
        } finally {
            finish.countDown();
            executor.shutdownNow();
        }
    }

    @Test
    void allowsAnotherRequestAfterFailure() throws Exception {
        IndexingProcessGuard guard = new IndexingProcessGuard();
        IOException failure = new IOException("Indexing failed");
        assertSame(failure, assertThrows(IOException.class, () -> guard.run(() -> {
            throw failure;
        })));
        assertEquals(ProArcResponse.STATUS_SUCCESS,
                guard.run(() -> new ProArcResponse<>()).getStatus());
    }

    @Test
    void allowsAnotherRequestAfterUncheckedFailure() throws Exception {
        IndexingProcessGuard guard = new IndexingProcessGuard();
        assertThrows(IllegalStateException.class, () -> guard.run(() -> {
            throw new IllegalStateException("Cannot create batch");
        }));
        assertEquals(ProArcResponse.STATUS_SUCCESS,
                guard.run(() -> new ProArcResponse<>()).getStatus());
    }
}
