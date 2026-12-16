package cz.cas.lib.proarc.common.notification;

/** Missing preferences default to enabled. System notifications are always enabled. */
public record NotificationPreferences(boolean komentarWf, boolean obecnyChat) {
    public static NotificationPreferences defaults() {
        return new NotificationPreferences(true, true);
    }

    public boolean isSystem() {
        return true;
    }
}
