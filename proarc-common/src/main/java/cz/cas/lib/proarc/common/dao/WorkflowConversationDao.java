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

import cz.cas.lib.proarc.common.workflow.model.WorkflowConversation;
import java.math.BigDecimal;
import java.util.List;

public interface WorkflowConversationDao extends Dao {

    WorkflowConversation create();

    /**
     * Inserts a new immutable message. A null jobId denotes the general chat.
     * Notifies previous job authors, or all other users for the general chat.
     * Uses the caller's transaction, which must be committed or rolled back by the caller.
     * The message ID and creation time are assigned on insertion.
     */
    void append(WorkflowConversation message);

    default List<WorkflowConversation> findChatMessages(BigDecimal afterId, int limit) {
        return findChatMessages(afterId, null, limit);
    }

    /**
     * General chat only, oldest first within the page. Without a cursor, selects the latest messages.
     * Exclusive beforeId selects the preceding page; exclusive afterId selects the next new messages.
     * Only one cursor may be supplied.
     */
    List<WorkflowConversation> findChatMessages(BigDecimal afterId, BigDecimal beforeId, int limit);

    WorkflowConversation find(BigDecimal id);

    /** Oldest first, ordered by creation time and then ID. */
    List<WorkflowConversation> findByJobId(BigDecimal jobId);
}
