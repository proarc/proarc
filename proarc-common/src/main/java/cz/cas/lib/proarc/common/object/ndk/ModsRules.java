/*
 * Copyright (C) 2022 Lukas Sykora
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
package cz.cas.lib.proarc.common.object.ndk;

import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.mods.ModsUtils;
import cz.cas.lib.proarc.common.mods.ndk.NdkMapper;
import cz.cas.lib.proarc.common.object.emods.BdmArticleMapper;
import cz.cas.lib.proarc.common.object.emods.BornDigitalModsPlugin;
import cz.cas.lib.proarc.common.object.oldprint.OldPrintPlugin;
import cz.cas.lib.proarc.common.storage.DigitalObjectException;
import cz.cas.lib.proarc.common.storage.DigitalObjectValidationException;
import cz.cas.lib.proarc.mods.DateDefinition;
import cz.cas.lib.proarc.mods.GenreDefinition;
import cz.cas.lib.proarc.mods.LocationDefinition;
import cz.cas.lib.proarc.mods.ModsDefinition;
import cz.cas.lib.proarc.mods.OriginInfoDefinition;
import cz.cas.lib.proarc.mods.PartDefinition;
import cz.cas.lib.proarc.mods.PhysicalLocationDefinition;
import cz.cas.lib.proarc.mods.RelatedItemDefinition;
import java.time.LocalDate;
import java.time.YearMonth;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.apache.commons.configuration2.Configuration;

/**
 * Checks Mods rules.
 *
 * @author Lukas Sykora
 */
public class ModsRules {

    private String modelId;
    private ModsDefinition mods;
    private DigitalObjectValidationException exception;
    private NdkMapper.Context context;
    private AppConfiguration config;
    private String parentModel;
    private String parentPid;

    private static final String PROP_MODS_PHYSICAL_LOCATION_SIGLA = "metadata.mods.location.physicalLocation.sigla";
    private List<String> acceptableSiglaId;

    public static final String ERR_NDK_SUPPLEMENT_GENRE_TYPE = "Err_Ndk_Supplement_Genre_Type";
    public static final String ERR_NDK_MODEL_GENRE_TYPE = "Err_Ndk_Model_Genre_Type";
    public static final String ERR_NDK_MODEL_PAGE_TYPE = "Err_Ndk_Model_Page_Type";
    public static final String ERR_NDK_MODEL_PAGE_TYPE_MISSING = "Err_Ndk_Model_Page_Type_Missing";
    public static final String ERR_NDK_ORIGININFO_DATEISSSUED = "Err_Ndk_OriginInfo_DateIssued";
    public static final String ERR_NDK_PHYSICALLOCATION_MULTIPLE = "Err_Ndk_PhysicalLocation_Multiple";
    public static final String ERR_NDK_PHYSICALLOCATION_SIGLA = "Err_Ndk_PhysicalLocation_Sigla";
    public static final String ERR_NDK_RELATEDITEM_PHYSICALLOCATION_SIGLA = "Err_Ndk_RelatedItem_PhysicalLocation_Sigla";

    private static final Set<String> PICTURE_GENRE_MAP = new HashSet<>(Arrays.asList("photograph", "chart", "graphic", "illustration", "advertisement", "map", "plate", "table", "technicalPlanScheme", "unspecified"));
    private static final Set<String> ARTICLE_GENRE_MAP = new HashSet<>(Arrays.asList("abstract", "annotation", "bibliography", "dedication", "afterword", "editorsNote", "mainArticle", "advertisement",
            "bibliographicalPortrait", "obituary", "sheetMusic", "tableOfContents", "preface", "contributors", "review", "index", "summary", "interview", "study", "technicalPlanScheme", "introduction",
            "editorial", "conclusion", "news", "otherNote", "unspecified"));
    private static final Set<String> E_ARTICLE_GENRE_TYPE = new HashSet<>(Arrays.asList("cover", "colophon", "obituary",  "biographical portrait", "interview", "annotations", "title page", "direktory", "news", "table of content",
            "advertisement", "abstract", "introduction", "review", "dedication", "bibliography", "editorsNote", "preface", "main article", "index", "unspecified"));
    private static final Set<String> CHAPTER_GENRE_MAP = new HashSet<>(Arrays.asList("abstract", "annotation", "bibliography", "article", "dedication", "afterword", "editorsNote", "advertisement", "chapter", "bibliographicalPortrait", "obituary", "sheetMusic", "tableOfContents", "subchapter", "preface", "contributors", "review", "index", "summary", "interview", "study", "technicalPlanScheme", "introduction", "conclusion", "otherNote", "unspecified"));
//    private static final Set<String> E_CHAPTER_GENRE_MAP = new HashSet<>(Arrays.asList("abstract", "bibliography", "article", "dedication", "editorsNote", "advertisement", "chapter",  "tableOfContents",  "preface", "review", "index", "introduction", "unspecified"));

    private static final Set<String> COMMON_PAGE_PART_TYPES = new HashSet<>(Arrays.asList(
            "cover", "frontCover", "backCover", "errata", "spine", "normalPage", "blank", "jacket",
            "frontEndPaper", "backEndPaper", "frontEndSheet", "backEndSheet", "frontJacket",
            "listOfIllustrations", "listOfMaps", "listOfTables", "colophon", "titlePage", "flyleaf",
            "bibliography", "dedication", "afterword", "illustration", "advertisement", "map",
            "sheetMusic", "tableOfContents", "preface", "index", "table", "introduction", "conclusion"));
    private static final Set<String> SPECIAL_PAGE_PART_TYPES = new HashSet<>(Arrays.asList(
            "imgDisc", "manuscriptNotes", "calibrationTable", "fragmentsOfBookbinding", "scaleReference"));
    public static final Set<String> MONOGRAPH_PAGE_PART_TYPES = pagePartTypes(
            "appendix", "frontispiece", "impressum", "edge", "imprimatur", "booklet");
    public static final Set<String> PERIODICAL_PAGE_PART_TYPES = pagePartTypes();

    public static boolean isPageTypeRequired(String modelId) {
        if (modelId == null) {
            return false;
        }
        int separator = modelId.lastIndexOf('/');
        String normalizedModel = separator < 0 ? modelId : modelId.substring(separator + 1);
        return NdkPlugin.MODEL_NDK_PAGE.equals(normalizedModel)
                || OldPrintPlugin.MODEL_PAGE.equals(normalizedModel);
    }

    private ModsRules() {}

    public ModsRules(String modelId, ModsDefinition mods, DigitalObjectValidationException ex, NdkMapper.Context context, AppConfiguration appConfiguration) {
        this.modelId = modelId;
        this.mods = mods;
        this.exception = ex;
        this.context = context;
        this.config = appConfiguration;
        this.parentModel = null;
        this.parentPid = null;
    }

    public ModsRules(String modelId, ModsDefinition mods, DigitalObjectValidationException ex, String parentModel, String parentPid, AppConfiguration appConfiguration) {
        this.modelId = modelId;
        this.mods = mods;
        this.exception = ex;
        this.context = null;
        this.config = appConfiguration;
        this.parentModel = parentModel;
        this.parentPid = parentPid;
    }

    public void check() throws DigitalObjectValidationException {
        checkGenreType(mods, modelId);
        checkDateIssued(mods, modelId);
        checkPhysicalLocation(mods.getLocation());
        checkRelatedItemPhysicalLocation(mods.getRelatedItem());

        if (!exception.getValidations().isEmpty()) {
            throw exception;
        }
    }

    public void checkExtended() throws DigitalObjectValidationException {
        checkGenreType(mods, modelId);
        checkDateIssued(mods, modelId);
        checkPhysicalLocation(mods.getLocation());
        checkPhysicalLocationCount(mods.getLocation());
        checkRelatedItemPhysicalLocation(mods.getRelatedItem());

        if (!exception.getValidations().isEmpty()) {
            throw exception;
        }
    }

    public void checkPhysicalLocation(List<LocationDefinition> locations) {
        checkPhysicalLocation(locations, ERR_NDK_PHYSICALLOCATION_SIGLA);
    }

    public void checkPhysicalLocationCount(List<LocationDefinition> locations) {
        if (locations.size() > 1) {
            if (!NdkPlugin.MODEL_MONOGRAPHTITLE.equals(modelId)) {
                exception.addValidation("MODS rules", ERR_NDK_PHYSICALLOCATION_MULTIPLE, true);
            }
        }
    }

    public void checkRelatedItemPhysicalLocation(List<RelatedItemDefinition> relatedItems) {
        for (RelatedItemDefinition relatedItem : relatedItems) {
            checkPhysicalLocation(relatedItem.getLocation(), ERR_NDK_RELATEDITEM_PHYSICALLOCATION_SIGLA);
        }
    }

    public void checkPhysicalLocation(List<LocationDefinition> locations, String bundleKey) {
        for (LocationDefinition location : locations) {
            for (PhysicalLocationDefinition physicalLocation : location.getPhysicalLocation()) {
                if ("siglaADR".equals(physicalLocation.getAuthority())) {
                    List<String> accepted = config.getModsOptions().getAcceptableSiglaId();
                    if (!accepted.contains(physicalLocation.getValue())) {
                        exception.addValidation("MODS rules", bundleKey, false, physicalLocation.getValue());
                    }
                }
            }
        }
    }

    public void checkGenreType(ModsDefinition mods, String modelId) {
        if (NdkPlugin.MODEL_PERIODICALSUPPLEMENT.equals(modelId)) {
            String expectedType = getExpectedType();
            if (mods != null) {
                for (GenreDefinition genre : mods.getGenre()) {
                    if (expectedType == null) {
                        continue; // nenalezen expected type
                    } else if (!expectedType.equals(genre.getType())) {
                        exception.addValidation("MODS rules", ERR_NDK_SUPPLEMENT_GENRE_TYPE, false, expectedType, genre.getType());
                    }
                }
            }
        } else if (NdkPlugin.MODEL_CHAPTER.equals(modelId) || NdkEbornPlugin.MODEL_ECHAPTER.equals(modelId) || OldPrintPlugin.MODEL_CHAPTER.equals(modelId)
                || NdkPlugin.MODEL_ARTICLE.equals(modelId) || NdkPlugin.MODEL_PICTURE.equals(modelId) || BornDigitalModsPlugin.MODEL_ARTICLE.equals(modelId)
                || NdkEbornPlugin.MODEL_EARTICLE.equals(modelId)) {
            for (GenreDefinition genre : mods.getGenre()) {
                String genreType = genre.getType();
                if (genreType != null && !genreType.isEmpty()) {
                    if (NdkPlugin.MODEL_CHAPTER.equals(modelId) || NdkEbornPlugin.MODEL_ECHAPTER.equals(modelId) || OldPrintPlugin.MODEL_CHAPTER.equals(modelId)) {
                        if (!CHAPTER_GENRE_MAP.contains(genreType)) {
                            exception.addValidation("MODS rules", ERR_NDK_MODEL_GENRE_TYPE, false, genreType, modelId);
                        }
                    } else if (NdkPlugin.MODEL_ARTICLE.equals(modelId)) {
                        if (!ARTICLE_GENRE_MAP.contains(genreType)) {
                            exception.addValidation("MODS rules", ERR_NDK_MODEL_GENRE_TYPE, false, genreType, modelId);
                        }
                    } else if (NdkEbornPlugin.MODEL_EARTICLE.equals(modelId)) {
                        if (!(E_ARTICLE_GENRE_TYPE.contains(genreType))) {
                            exception.addValidation("MODS rules", ERR_NDK_MODEL_GENRE_TYPE, false, genreType, modelId);
                        }
                    } else if (BornDigitalModsPlugin.MODEL_ARTICLE.equals(modelId)) {
                        if (!(E_ARTICLE_GENRE_TYPE.contains(genreType) || BdmArticleMapper.GENRE_PEER_REVIEWED_TYPE.equals(genreType))) {
                            exception.addValidation("MODS rules", ERR_NDK_MODEL_GENRE_TYPE, false, genreType, modelId);
                        }
                    } else if (NdkPlugin.MODEL_PICTURE.equals(modelId)) {
                        if (!PICTURE_GENRE_MAP.contains(genreType)) {
                            exception.addValidation("MODS rules", ERR_NDK_MODEL_GENRE_TYPE, false, genreType, modelId);
                        }
                    }
                }
            }
        } else if (NdkPlugin.MODEL_PAGE.equals(modelId) || NdkPlugin.MODEL_NDK_PAGE.equals(modelId) || OldPrintPlugin.MODEL_PAGE.equals(modelId)) {
            String currentParentModel = getParentModel();
//            if (currentParentModel == null || currentParentModel.isEmpty()) {
//                return;
//            }
            Set<String> allowedPageTypes = getPagePartTypes(currentParentModel);
            for (PartDefinition part : mods.getPart()) {
                String pageType = part.getType();
                if (pageType != null && !pageType.trim().isEmpty()) {
                    if (!allowedPageTypes.contains(pageType)) {
                        exception.addValidation("MODS rules", ERR_NDK_MODEL_PAGE_TYPE, false, pageType, currentParentModel);
                    }
                }
            }
        }
    }

    public void checkDateIssued(ModsDefinition mods, String modelId) {
        checkDateIssuedFormat(mods, modelId);
        checkDateIssuedValidity(mods, modelId);
    }

    private void checkDateIssuedValidity(ModsDefinition mods, String modelId) {
        if (NdkPlugin.MODEL_PERIODICALISSUE.equals(modelId) || NdkPlugin.MODEL_PERIODICALSUPPLEMENT.equals(modelId) ||
                NdkEbornPlugin.MODEL_EPERIODICALISSUE.equals(modelId) || NdkEbornPlugin.MODEL_EPERIODICALSUPPLEMENT.equals(modelId)) {
            if (mods != null) {
                for (OriginInfoDefinition originInfo : mods.getOriginInfo()) {
                    for (DateDefinition date : originInfo.getDateIssued()) {
                        checkDateValidity(date.getValue(), getParentMods());
                    }
                }
            }
        }
    }

    public void checkDateIssuedFormat(ModsDefinition mods, String modelId) {
        if (NdkPlugin.MODEL_PERIODICALISSUE.equals(modelId) || NdkPlugin.MODEL_PERIODICALSUPPLEMENT.equals(modelId) ||
                NdkEbornPlugin.MODEL_EPERIODICALISSUE.equals(modelId) || NdkEbornPlugin.MODEL_EPERIODICALSUPPLEMENT.equals(modelId)) {
            if (mods != null) {
                for (OriginInfoDefinition originInfo : mods.getOriginInfo()) {
                    for (DateDefinition date : originInfo.getDateIssued()) {
                        checkDateFormat(date.getValue());
                    }
                }
            }
        }
    }

    private void checkDateValidity(String value, ModsDefinition parentMods) {
        if (parentMods == null) {
            return;
        }
//        if (value.contains(".")) {
//            value = value.substring(value.lastIndexOf(".") + 1);
//        }
        String parentDate = getDateIssued(parentMods);
        if (parentDate != null && !DatumValidator.isDateIssuedValid(parentDate, value)) {
            exception.addValidation("MODS rules", ERR_NDK_ORIGININFO_DATEISSSUED, true, value);
        }
    }

    private String getDateIssued(ModsDefinition parentMods) {
        for (OriginInfoDefinition originInfo : parentMods.getOriginInfo()) {
            for (DateDefinition date : originInfo.getDateIssued()) {
                if (date.getValue() != null && !date.getValue().isEmpty()) {
                    return date.getValue();
                }
            }
        }
        return null;
    }

    private ModsDefinition getParentMods() {
        if (parentPid == null) {
            if (context != null && context.getHandler() != null && context.getHandler().getParameterParent() != null &&
                    context.getHandler().getParameterParent().getFedoraObject() != null && context.getHandler().getParameterParent().getFedoraObject().getPid() != null) {
                parentPid = context.getHandler().getParameterParent().getFedoraObject().getPid();
            }
        }
        if (parentPid == null) {
            return null;
        }
        try {
            ModsDefinition parentMods = ModsUtils.getMods(parentPid);
            return parentMods;
        } catch (DigitalObjectException e) {
            return null;
        }
    }

    private void checkDateFormat(String value) {
        if (value != null && !value.isEmpty()) {
            if (!DatumValidator.isValid(value)) {
                exception.addValidation("MODS rules", ERR_NDK_ORIGININFO_DATEISSSUED, false, value);
            }
        }
    }

    private String getExpectedType() {
        String currentParentModel = getParentModel();
        if (currentParentModel == null) {
            return null;
        } else if (NdkPlugin.MODEL_PERIODICALISSUE.equals(currentParentModel)) {
            return "issue_supplement";
        } else if (NdkPlugin.MODEL_PERIODICALVOLUME.equals(currentParentModel)) {
            return "volume_supplement";
        }
        return null;
    }

    private String getParentModel() {
        if ((parentModel == null || parentModel.isEmpty()) && context != null) {
            parentModel = context.getParentModel();
        }
        return parentModel;
    }

    public static Set<String> getPagePartTypes(String parentModel) {
        if (NdkPlugin.MODEL_PERIODICALISSUE.equals(parentModel) || NdkPlugin.MODEL_PERIODICALSUPPLEMENT.equals(parentModel)) {
            return PERIODICAL_PAGE_PART_TYPES;
        }
        return MONOGRAPH_PAGE_PART_TYPES;
    }

    private static Set<String> pagePartTypes(String... additionalTypes) {
        Set<String> result = new HashSet<>(COMMON_PAGE_PART_TYPES);
        result.addAll(SPECIAL_PAGE_PART_TYPES);
        result.addAll(Arrays.asList(additionalTypes));
        return Collections.unmodifiableSet(result);
    }

    public static ModsRules getOptions(Configuration config) {
        ModsRules options = new ModsRules();

        String[] modsRules = config.getStringArray(PROP_MODS_PHYSICAL_LOCATION_SIGLA);
        options.setAcceptableSiglaId(Arrays.asList(modsRules));
        return options;
    }

    public List<String> getAcceptableSiglaId() {
        return acceptableSiglaId;
    }

    public void setAcceptableSiglaId(List<String> acceptableSiglaId) {
        this.acceptableSiglaId = acceptableSiglaId;
    }

    public static class DatumValidator {
        private static final Pattern YEAR_PATTERN = Pattern.compile("(?<!\\d)(\\d{4})(?!\\d)");
        private static final Pattern SINGLE_YEAR_PATTERN = Pattern.compile("^\\d{4}$");
        private static final Pattern YEAR_RANGE_PATTERN = Pattern.compile("^(\\d{4})-(\\d{4})$");

        private static String[] regexPatterns = {
                "^\\d{2}\\.\\d{2}\\.\\d{4}$",                           // DD.MM.RRRR
                "^\\d{2}\\.\\d{4}$",                                    // MM.RRRR
                "^\\d{4}$",                                             // RRRR
                "^\\d{4}-\\d{4}$",                                     // RRRR-RRRR
                "^\\d{2}\\.\\-\\d{2}\\.\\d{4}$",                        // MM.-MM.RRRR
                "^\\d{2}\\.\\d{4}-\\d{2}\\.\\d{4}$",                    // MM.RRRR-MM.RRRR
                "^\\d{2}\\.\\d{2}\\.\\-\\d{2}\\.\\d{2}\\.\\d{4}$",      // DD.MM.-DD.MM.RRRR
                "^\\d{2}\\.\\d{2}\\.\\d{4}-\\d{2}\\.\\d{2}\\.\\d{4}$",  // DD.MM.RRRR-DD.MM.RRRR
                "^\\d{2}\\.\\-\\d{2}\\.\\d{2}\\.\\d{4}$"                // DD.-DD.MM.RRRR
        };

        private static boolean isBefore(String first, String last) {
            if (isValidFullDate(first) && isValidFullDate(last)) {
                DateTimeFormatter formatter = DateTimeFormatter.ofPattern("dd.MM.yyyy");
                LocalDate firstDate = LocalDate.parse(first, formatter);
                LocalDate lastDate = LocalDate.parse(last, formatter);
                return firstDate.isBefore(lastDate);
            } else if (isValidMonthYear(first) && isValidMonthYear(last)) {
                DateTimeFormatter formatter = DateTimeFormatter.ofPattern("MM.yyyy");
                YearMonth firstMonth = YearMonth.parse(first, formatter);
                YearMonth lastMonth = YearMonth.parse(last, formatter);
                return firstMonth.isBefore(lastMonth);
            }
            return false;
        }

        // Kontrola formátu DD.MM.RRRR
        public static boolean isValidFullDate(String datum) {
            try {
                DateTimeFormatter formatter = DateTimeFormatter.ofPattern("dd.MM.uuuu").withResolverStyle(ResolverStyle.STRICT);
                LocalDate.parse(datum, formatter); // Zde kontrolujeme, zda datum existuje (tj. např. 31.02. selže)
                return true;
            } catch (DateTimeParseException e) {
                return false;
            }
        }

        // Kontrola formátu MM.RRRR
        public static boolean isValidMonthYear(String datum) {
            try {
                DateTimeFormatter formatter = DateTimeFormatter.ofPattern("MM.yyyy");
                YearMonth.parse(datum, formatter);
                return true;
            } catch (DateTimeParseException e) {
                return false;
            }
        }

        // Kontrola formátu RRRR (jen rok)
        public static boolean isValidYear(String datum) {
            try {
                int year = Integer.parseInt(datum);
                return year >= 0;  // Základní kontrola roku
            } catch (NumberFormatException e) {
                return false;
            }
        }

        public static boolean isValidYearRange(String datum) {
            Matcher matcher = YEAR_RANGE_PATTERN.matcher(datum);
            if (!matcher.matches()) {
                return false;
            }
            int firstYear = Integer.parseInt(matcher.group(1));
            int lastYear = Integer.parseInt(matcher.group(2));
            return firstYear < lastYear;
        }

        // Kontrola formátu MM.-MM.RRRR
        public static boolean isValidMultiMonthYear(String datum) {
            String[] parts = datum.split("\\.-");
            if (parts.length == 2) {
                String value1 = parts[0] + "." + parts[1].split("\\.")[1];
                return isValidMonthYear(value1) && isValidMonthYear(parts[1]) && isBefore(value1, parts[1]);
            }
            return false;
        }

        // Kontrola formátu MM.RRRR-MM.RRRR
        public static boolean isValidMonthYearRange(String datum) {
            String[] parts = datum.split("-");
            if (parts.length == 2) {
                return isValidMonthYear(parts[0]) && isValidMonthYear(parts[1]) && isBefore(parts[0], parts[1]);
            }
            return false;
        }

        // Kontrola formátu DD.MM.RRRR-DD.MM.RRRR
        public static boolean isValidFullDateRange(String datum) {
            String[] parts = datum.split("-");
            if (parts.length == 2) {
                return isValidFullDate(parts[0]) && isValidFullDate(parts[1]) && isBefore(parts[0], parts[1]);
            }
            return false;
        }

        // Kontrola formátu DD.MM.-DD.MM.RRRR
        public static boolean isValidMultiDayRange(String datum) {
            String[] parts = datum.split("\\.-");
            if (parts.length == 2) {
                String value1 = parts[0] + "." + parts[1].split("\\.")[2];
                return isValidFullDate(value1) && isValidFullDate(parts[1]) && isBefore(value1, parts[1]);
            }
            return false;
        }

        // Kontrola formátu DD.-DD.MM.RRRR
        public static boolean isValidMultiDaySameMonth(String datum) {
            String[] parts = datum.split("\\.-");
            if (parts.length == 2) {
                String value1 = parts[0] + "." + parts[1].split("\\.")[1] + "." + parts[1].split("\\.")[2];
                return isValidFullDate(value1) && isValidFullDate(parts[1]) && isBefore(value1, parts[1]);
            }
            return false;
        }

        private static boolean isValidFormat(String datum) {
            // Procházíme seznam regulárních výrazů a kontrolujeme shodu
            for (String pattern : regexPatterns) {
                if (Pattern.matches(pattern, datum)) {
                    return true;
                }
            }
            return false;  // Pokud datum neodpovídá žádnému formátu
        }

        public static boolean isValidValue(String datum) {
            return isValidFullDate(datum) ||
                    isValidMonthYear(datum) ||
                    isValidYear(datum) ||
                    isValidYearRange(datum) ||
                    isValidMultiMonthYear(datum) ||
                    isValidMonthYearRange(datum) ||
                    isValidMultiDayRange(datum) ||
                    isValidFullDateRange(datum) ||
                    isValidMultiDaySameMonth(datum);
        }

        public static boolean isValid(String datum) {
            return isValidFormat(datum) && isValidValue(datum);
        }

        public static boolean isDateIssuedValid(String parentDateIssued, String dateIssued) {
            if (parentDateIssued == null || dateIssued == null) {
                return false;
            }
            if (parentDateIssued.equals(dateIssued)) {
                return true;
            }

            Matcher rangeMatcher = YEAR_RANGE_PATTERN.matcher(parentDateIssued);
            if (rangeMatcher.matches()) {
                int startYear = Integer.parseInt(rangeMatcher.group(1));
                int endYear = Integer.parseInt(rangeMatcher.group(2));
                for (Integer year : findYears(dateIssued)) {
                    if (startYear <= year && year <= endYear) {
                        return true;
                    }
                }
                return false;
            }

            if (SINGLE_YEAR_PATTERN.matcher(parentDateIssued).matches()) {
                int parentYear = Integer.parseInt(parentDateIssued);
                return findYears(dateIssued).contains(parentYear);
            }
            return dateIssued.contains(parentDateIssued);
        }

        private static List<Integer> findYears(String dateIssued) {
            List<Integer> years = new ArrayList<>();
            Matcher matcher = YEAR_PATTERN.matcher(dateIssued);
            while (matcher.find()) {
                years.add(Integer.parseInt(matcher.group(1)));
            }
            return years;
        }
    }
}
