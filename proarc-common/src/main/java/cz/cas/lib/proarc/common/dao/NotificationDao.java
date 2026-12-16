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
package cz.cas.lib.proarc.common.dao;

import cz.cas.lib.proarc.common.notification.Notification;
import cz.cas.lib.proarc.common.notification.NotificationPreferences;
import java.math.BigDecimal;
import java.util.List;

public interface NotificationDao extends Dao {

    Notification create();

    NotificationPreferences getPreferences(Integer userId);

    void savePreferences(Integer userId, NotificationPreferences preferences);

    /** Inserts a new notification; updates are restricted to marking it read. */
    void insert(Notification notification);

    Notification find(BigDecimal id, Integer userId);

    /** Newest first; null state selects both read and unread notifications. */
    default List<Notification> findByUserId(Integer userId, Notification.State state) {
        return findByUserId(userId, state, null);
    }

    /** Null group selects all groups; state and group filters can be combined. */
    List<Notification> findByUserId(Integer userId, Notification.State state, Notification.Group group);

    int countUnread(Integer userId);

    boolean hasUnread(Integer userId);

    /** Includes read notifications, so acknowledging a warning does not send it again. */
    boolean hasSystemNotification(Integer userId, String label);

    /** Marks a notification read only when it belongs to the specified recipient. */
    boolean markRead(BigDecimal id, Integer userId);

    default int markAllRead(Integer userId) {
        return markAllRead(userId, null);
    }

    /** Marks unread notifications of this recipient; null group selects all groups. */
    int markAllRead(Integer userId, Notification.Group group);
}
