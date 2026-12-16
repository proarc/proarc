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

import cz.cas.lib.proarc.common.workflow.model.WorkflowUserGroup;
import java.math.BigDecimal;
import java.util.List;

public interface WorkflowUserGroupDao extends Dao {

    WorkflowUserGroup create();

    void update(WorkflowUserGroup group) throws ConcurrentModificationException;

    WorkflowUserGroup find(BigDecimal id);

    List<WorkflowUserGroup> findAll();

    List<WorkflowUserGroup> findByUserId(Integer userId);

    List<Integer> findMemberIds(BigDecimal groupId);

    void addMember(BigDecimal groupId, Integer userId);

    void removeMember(BigDecimal groupId, Integer userId);

    /** Removes the group and its memberships only if no job references it. */
    void delete(BigDecimal id);
}
