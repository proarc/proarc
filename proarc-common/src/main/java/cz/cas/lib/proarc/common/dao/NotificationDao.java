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
import java.math.BigDecimal;
import java.util.List;

public interface NotificationDao extends Dao {

    Notification create();

    /** Inserts a new notification; updates are restricted to marking it read. */
    void insert(Notification notification);

    Notification find(BigDecimal id, Integer userId);

    /** Newest first; null state selects both read and unread notifications. */
    List<Notification> findByUserId(Integer userId, Notification.State state);

    int countUnread(Integer userId);

    boolean hasUnread(Integer userId);

    /** Marks a notification read only when it belongs to the specified recipient. */
    boolean markRead(BigDecimal id, Integer userId);

    int markAllRead(Integer userId);
}
