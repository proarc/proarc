package cz.cas.lib.proarc.common.notification;

import cz.cas.lib.proarc.common.info.ServerUsage;
import cz.cas.lib.proarc.common.user.UserManager;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.function.BiConsumer;
import java.util.function.Supplier;
import java.util.logging.Level;
import java.util.logging.Logger;

/** Checks server statistics once a minute and notifies all users, regardless of permissions. */
public final class DiskNotificationMonitor implements AutoCloseable {

    private static final Logger LOG = Logger.getLogger(DiskNotificationMonitor.class.getName());
    private final Path actualFile;
    private final double threshold;
    private final Supplier<List<Integer>> recipients;
    private final BiConsumer<List<Integer>, String> notify;
    private ScheduledExecutorService executor;

    public DiskNotificationMonitor(Path actualFile, double threshold, UserManager users,
            WorkflowCollaborationManager collaboration) {
        this(actualFile, threshold, () -> users.findAll().stream()
                .map(user -> user.getId()).toList(), collaboration::notifySystem);
    }

    DiskNotificationMonitor(Path actualFile, double threshold, Supplier<List<Integer>> recipients,
            BiConsumer<List<Integer>, String> notify) {
        if (!Double.isFinite(threshold) || threshold <= 0 || threshold > 100) {
            throw new IllegalArgumentException("Disk notification threshold must be in (0, 100]");
        }
        this.actualFile = actualFile;
        this.threshold = threshold;
        this.recipients = recipients;
        this.notify = notify;
    }

    public synchronized void start() {
        close();
        executor = Executors.newSingleThreadScheduledExecutor(task -> {
            Thread thread = new Thread(task, "proarc-disk-notifications");
            thread.setDaemon(true);
            return thread;
        });
        executor.scheduleWithFixedDelay(() -> {
            try {
                check();
            } catch (RuntimeException ex) {
                LOG.log(Level.WARNING, "Cannot check disk notifications", ex);
            }
        }, 0, 1, TimeUnit.MINUTES);
    }

    void check() {
        if (!Files.exists(actualFile)) {
            return;
        }
        ServerUsage.Sample sample = ServerUsage.current(actualFile, null).actual();
        if (sample == null) {
            return;
        }
        List<Integer> userIds = null;
        for (ServerUsage.Disk disk : sample.disks()) {
            if (disk.error() == null && disk.totalBytes() > 0
                    && disk.usedBytes().doubleValue() / disk.totalBytes() * 100 > threshold) {
                if (userIds == null) {
                    userIds = recipients.get();
                }
                // Stable text per disk and sample day deduplicates after restart or marking read.
                String label = "Disk " + disk.name() + " [" + disk.id() + "] (" + disk.path()
                        + ") překročil limit " + threshold + " % využití (" + sample.date() + ").";
                notify.accept(userIds, label);
            }
        }
    }

    @Override
    public synchronized void close() {
        if (executor != null) {
            executor.shutdownNow();
            executor = null;
        }
    }
}
