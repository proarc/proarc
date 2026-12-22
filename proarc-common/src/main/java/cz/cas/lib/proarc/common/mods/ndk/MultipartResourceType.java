package cz.cas.lib.proarc.common.mods.ndk;

import cz.cas.lib.proarc.common.process.export.mets.Const;
import cz.cas.lib.proarc.mods.ModsDefinition;
import cz.cas.lib.proarc.mods.TypeOfResourceDefinition;

/** Standard genre and DC model of a multipart document's resource type. */
enum MultipartResourceType {
    TEXT("text", Const.GENRE_VOLUME, null, null),
    MAP("cartographic", Const.GENRE_CARTOGRAPHIC, "model:map", "model:mapunit"),
    GRAPHIC("still image", Const.GENRE_GRAPHIC, "model:graphic", "model:graphicunit"),
    SHEET_MUSIC("notated music", "sheetmusic", "model:sheetmusic", "model:sheetmusicunit");

    private final String resource;
    private final String genre;
    private final String titleDcType;
    private final String unitDcType;

    MultipartResourceType(String resource, String genre, String titleDcType, String unitDcType) {
        this.resource = resource;
        this.genre = genre;
        this.titleDcType = titleDcType;
        this.unitDcType = unitDcType;
    }

    static MultipartResourceType from(ModsDefinition mods) {
        for (TypeOfResourceDefinition resource : mods.getTypeOfResource()) {
            if (resource.getValue() != null && !resource.getValue().isBlank()) {
                for (MultipartResourceType type : values()) {
                    if (type.resource.equals(resource.getValue())) {
                        return type;
                    }
                }
                return TEXT;
            }
        }
        return TEXT;
    }

    String titleDcType(String defaultType) {
        return titleDcType == null ? defaultType : titleDcType;
    }

    String unitDcType(String defaultType) {
        return unitDcType == null ? defaultType : unitDcType;
    }

    void updateUnitGenre(ModsDefinition mods, String textGenre) {
        String requiredGenre = this == TEXT ? textGenre : genre;
        for (MultipartResourceType type : values()) {
            if (!requiredGenre.equals(type.genre)) {
                MapperUtils.removeGenre(mods, type.genre);
            }
        }
        MapperUtils.removeGenre(mods, Const.GENRE_EVOLUME_WRONG_SYNTAX);
        if (!requiredGenre.equals(Const.GENRE_EVOLUME)) {
            MapperUtils.removeGenre(mods, Const.GENRE_EVOLUME);
        }
        MapperUtils.addGenre(mods, requiredGenre);
    }
}
