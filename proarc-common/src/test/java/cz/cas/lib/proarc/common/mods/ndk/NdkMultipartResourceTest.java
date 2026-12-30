package cz.cas.lib.proarc.common.mods.ndk;

import cz.cas.lib.proarc.common.object.ndk.NdkEbornPlugin;
import cz.cas.lib.proarc.common.object.ndk.NdkMetadataHandler;
import cz.cas.lib.proarc.common.object.ndk.NdkPlugin;
import cz.cas.lib.proarc.common.object.oldprint.OldPrintPlugin;
import cz.cas.lib.proarc.mods.GenreDefinition;
import cz.cas.lib.proarc.mods.ModsDefinition;
import cz.cas.lib.proarc.mods.TypeOfResourceDefinition;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

class NdkMultipartResourceTest {

    private static final List<String> TITLE_MODELS = List.of(NdkPlugin.MODEL_MONOGRAPHTITLE,
            OldPrintPlugin.MODEL_MONOGRAPHTITLE, NdkEbornPlugin.MODEL_EMONOGRAPHTITLE);
    private static final List<String> UNIT_MODELS = List.of(NdkPlugin.MODEL_MONOGRAPHUNIT,
            OldPrintPlugin.MODEL_MONOGRAPHUNIT, NdkEbornPlugin.MODEL_EMONOGRAPHUNIT);

    @Test
    void resourceTypeDeterminesGenreAndDcForAllMultipartModels() {
        Map<String, String> resourceModels = Map.of("text", "monograph", "cartographic", "map",
                "still image", "graphic", "notated music", "sheetmusic");
        Map<String, String> resourceGenres = Map.of("text", "volume", "cartographic", "cartographic",
                "still image", "graphic", "notated music", "sheetmusic");
        for (String model : List.of(NdkPlugin.MODEL_MONOGRAPHTITLE, OldPrintPlugin.MODEL_MONOGRAPHTITLE,
                NdkEbornPlugin.MODEL_EMONOGRAPHTITLE, NdkPlugin.MODEL_MONOGRAPHUNIT,
                OldPrintPlugin.MODEL_MONOGRAPHUNIT, NdkEbornPlugin.MODEL_EMONOGRAPHUNIT)) {
            boolean unit = UNIT_MODELS.contains(model);
            boolean electronic = NdkMapper.isNdkEModel(model);
            NdkMapper mapper = NdkMapper.get(model);
            ModsDefinition mods = new ModsDefinition();
            TypeOfResourceDefinition resource = new TypeOfResourceDefinition();
            mods.getTypeOfResource().add(resource);
            GenreDefinition customGenre = new GenreDefinition();
            customGenre.setValue("custom genre");
            mods.getGenre().add(customGenre);
            NdkMapper.Context context = new NdkMapper.Context("uuid:volume");
            context.setOperation(NdkMetadataHandler.OPERATION_UPDATE);
            // Reuse the record to check removal of stale genres in both directions.
            for (String value : List.of("text", "cartographic", "still image", "notated music", "text",
                    "notated music", "still image", "cartographic", "text")) {
                resource.setValue(value);
                String dcModel = resourceModels.get(value) + (unit ? "unit" : "");
                if (electronic && "text".equals(value)) {
                    dcModel = "electronic" + dcModel;
                }
                String genre = unit ? resourceGenres.get(value) : "title";
                if (electronic && (!unit || "text".equals(value))) {
                    genre = "electronic " + genre;
                }
                for (int save = 0; save < 2; save++) {
                    mapper.createMods(mods, context);
                    assertEquals(List.of(genre, "custom genre"),
                            mods.getGenre().stream().map(GenreDefinition::getValue).toList(), model + ": " + value);
                    assertEquals(List.of("model:" + dcModel), mapper.createDc(mods, context).getTypes()
                            .stream().map(type -> type.getValue()).toList(), model + ": " + value);
                    assertEquals(value, resource.getValue());
                }
            }
        }
    }

    @Test
    void missingOrUnknownResourceUsesExistingDcDefaults() {
        for (List<String> models : List.of(TITLE_MODELS, UNIT_MODELS)) {
            for (String model : models) {
                NdkMapper mapper = NdkMapper.get(model);
                for (String value : List.of("", " ", "sound recording")) {
                    ModsDefinition mods = new ModsDefinition();
                    TypeOfResourceDefinition resource = new TypeOfResourceDefinition();
                    mods.getTypeOfResource().add(resource);
                    NdkMapper.Context context = new NdkMapper.Context("uuid:volume");
                    assertEquals(mapper.getDcType(), mapper.createDc(mods, context).getTypes().get(0).getValue());
                    resource.setValue(value);
                    assertEquals(mapper.getDcType(), mapper.createDc(mods, context).getTypes().get(0).getValue());
                }
            }
        }
    }

    @Test
    void savingMultipartDocumentsPreservesEveryExplicitResourceType() {
        for (String model : List.of(NdkPlugin.MODEL_MONOGRAPHTITLE, NdkPlugin.MODEL_MONOGRAPHUNIT,
                NdkEbornPlugin.MODEL_EMONOGRAPHUNIT)) {
            for (String value : List.of("text", "cartographic", "still image", "notated music")) {
                ModsDefinition mods = new ModsDefinition();
                TypeOfResourceDefinition resource = new TypeOfResourceDefinition();
                resource.setValue(value);
                mods.getTypeOfResource().add(resource);
                NdkMapper mapper = NdkMapper.get(model);
                NdkMapper.Context context = new NdkMapper.Context("uuid:volume");
                context.setOperation(NdkMetadataHandler.OPERATION_UPDATE);
                mapper.createMods(mods, context);
                mapper.createMods(mods, context);
                assertEquals(List.of(value), mods.getTypeOfResource().stream().map(TypeOfResourceDefinition::getValue).toList());
            }
        }
    }

    @Test
    void emptyVolumeRetainsTextDefaultAndDcModel() {
        NdkMapper mapper = NdkMapper.get(NdkPlugin.MODEL_MONOGRAPHUNIT);
        ModsDefinition mods = new ModsDefinition();
        NdkMapper.Context context = new NdkMapper.Context("uuid:volume");
        context.setOperation(NdkMetadataHandler.OPERATION_UPDATE);
        mapper.createMods(mods, context);
        assertEquals("text", mods.getTypeOfResource().get(0).getValue());
        assertEquals("model:monographunit", mapper.createDc(mods, context).getTypes().get(0).getValue());
    }
}
