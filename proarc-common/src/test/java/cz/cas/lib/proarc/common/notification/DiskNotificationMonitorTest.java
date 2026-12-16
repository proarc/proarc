package cz.cas.lib.proarc.common.notification;

import com.fasterxml.jackson.databind.ObjectMapper;
import cz.cas.lib.proarc.common.info.ServerUsage;
import cz.cas.lib.proarc.common.dao.DaoFactory;
import cz.cas.lib.proarc.common.dao.NotificationDao;
import cz.cas.lib.proarc.common.dao.Transaction;
import cz.cas.lib.proarc.common.user.UserManager;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import java.lang.reflect.Proxy;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import static org.junit.jupiter.api.Assertions.*;

class DiskNotificationMonitorTest {

    @TempDir
    Path directory;

    @Test
    void warnsOnlyAboveThresholdAndSkipsFailedOrEmptyDisks() throws Exception {
        Path file = directory.resolve("actual.json");
        List<String> warnings = new ArrayList<>();
        try (var monitor = new DiskNotificationMonitor(file, 95, () -> List.of(42), (users, label) -> {
            assertEquals(List.of(42), users);
            warnings.add(label);
        })) {
            monitor.check();
            assertTrue(warnings.isEmpty());
            write(file, "2026-12-15", 95);
            monitor.check();
            assertTrue(warnings.isEmpty());
            write(file, "2026-12-15", 96);
            monitor.check();
            assertEquals(1, warnings.size());
            assertTrue(warnings.get(0).contains("95.0 %"));
            assertTrue(warnings.get(0).contains("2026-12-15"));
            // Same day and threshold produces a stable deduplication label as usage changes.
            write(file, "2026-12-15", 99);
            monitor.check();
            assertEquals(warnings.get(0), warnings.get(1));
            write(file, "2026-12-16", 99);
            monitor.check();
            assertNotEquals(warnings.get(0), warnings.get(2));
            Files.writeString(file, "invalid json");
            monitor.check();
            assertEquals(3, warnings.size());
        }
    }

    @Test
    void defaultRecipientsIncludeEveryUserWithoutCheckingPermissions() throws Exception {
        Path file = directory.resolve("actual.json");
        write(file, "2026-12-15", 96);
        List<UserProfile> profiles = new ArrayList<>();
        for (int id : List.of(1, 2, 3)) {
            UserProfile profile = new UserProfile();
            profile.setId(id);
            profiles.add(profile);
        }
        UserManager users = (UserManager) Proxy.newProxyInstance(UserManager.class.getClassLoader(),
                new Class<?>[]{UserManager.class}, (target, method, args) -> {
                    assertEquals("findAll", method.getName());
                    return profiles;
                });
        List<Integer> recipients = new ArrayList<>();
        NotificationDao dao = (NotificationDao) Proxy.newProxyInstance(NotificationDao.class.getClassLoader(),
                new Class<?>[]{NotificationDao.class}, (target, method, args) -> {
                    switch (method.getName()) {
                        case "setTransaction": return null;
                        case "hasSystemNotification": return false;
                        case "create": return new Notification();
                        case "insert":
                            Notification notification = (Notification) args[0];
                            assertEquals(Notification.Group.system, notification.getGroup());
                            recipients.add(notification.getUserId());
                            return null;
                        default: throw new AssertionError(method.getName());
                    }
                });
        Transaction tx = new Transaction() {
            public void commit() { }
            public void rollback() { }
            public void close() { }
        };
        DaoFactory factory = (DaoFactory) Proxy.newProxyInstance(DaoFactory.class.getClassLoader(),
                new Class<?>[]{DaoFactory.class}, (target, method, args) -> {
                    switch (method.getName()) {
                        case "createTransaction": return tx;
                        case "createNotificationDao": return dao;
                        default: throw new AssertionError(method.getName());
                    }
                });
        try (var monitor = new DiskNotificationMonitor(file, 95, users, new WorkflowCollaborationManager(factory))) {
            monitor.check();
            assertEquals(List.of(1, 2, 3), recipients);
        }
    }

    @Test
    void acceptsCustomThresholdAndRejectsInvalidLimits() throws Exception {
        Path file = directory.resolve("actual.json");
        write(file, "2026-12-15", 91);
        List<String> warnings = new ArrayList<>();
        try (var monitor = new DiskNotificationMonitor(file, 90, () -> List.of(1),
                (users, label) -> warnings.add(label))) {
            monitor.check();
            assertEquals(1, warnings.size());
        }
        for (double invalid : new double[]{0, -1, 101, Double.NaN, Double.POSITIVE_INFINITY}) {
            assertThrows(IllegalArgumentException.class, () -> new DiskNotificationMonitor(
                    file, invalid, List::of, (users, label) -> fail()));
        }
    }

    private void write(Path file, String date, long used) throws Exception {
        var disks = List.of(new ServerUsage.Disk("data", "Data", "/data", 100L, used, 100 - used, null),
                new ServerUsage.Disk("empty", "Empty", "/empty", 0L, 0L, 0L, null),
                new ServerUsage.Disk("failed", "Failed", "/failed", null, null, null, "unavailable"));
        new ObjectMapper().writeValue(file.toFile(),
                new ServerUsage.Sample(1, date + "T12:00:00Z", date, disks));
    }
}
