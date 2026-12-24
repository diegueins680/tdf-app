{-# LANGUAGE OverloadedStrings #-}

-- | SQL predicates over the stored social event metadata that decide whether
-- an event may be shown: canonical imported-event visibility and the explicit
-- public flag the ordinary-viewer events list requires (EVT-LIST-VISIBILITY-001).
module TDF.Server.SocialEventMetadataVisibility
    ( explicitlyPublicMetadataClause
    , visibleImportedMetadataClause
    , postgresVisibleImportedMetadataClause
    ) where

import qualified Data.Text as T

-- An event is public only when its canonical metadata says so explicitly:
-- missing, blank, malformed or unsupported metadata is private.
explicitlyPublicMetadataClause :: T.Text -> T.Text -> T.Text
explicitlyPublicMetadataClause backendName metadataColumn
    | "postgres" `T.isInfixOf` backendName =
        "CASE WHEN " <> metadataColumn <> " IS NULL OR btrim(" <> metadataColumn <> ")='' OR NOT pg_input_is_valid("
            <> metadataColumn <> ",'jsonb') THEN FALSE ELSE ("
            <> postgresVisibleImportedMetadataClause metadataColumn
            <> ") AND jsonb_typeof((" <> metadataColumn <> ")::jsonb)='object' AND ("
            <> metadataColumn <> ")::jsonb->'isPublic'='true'::jsonb END"
    | "sqlite" `T.isInfixOf` backendName =
        "CASE WHEN " <> metadataColumn <> " IS NULL OR trim(" <> metadataColumn <> ")='' OR NOT json_valid("
            <> metadataColumn <> ") THEN 0 ELSE ("
            <> sqliteVisibleImportedMetadataClause metadataColumn
            <> ") AND json_type(" <> metadataColumn <> ")='object' AND json_type("
            <> metadataColumn <> ",'$.isPublic')='true' END"
    | otherwise = "1=0"

-- Keep the imported-event visibility predicate correlated with each candidate
-- row. This avoids expanding the complete retained import history into a NOT IN
-- parameter list on every page request. Both supported databases validate the
-- complete canonical metadata shape before reading isPublic, so malformed or
-- unsupported metadata fails closed.
visibleImportedMetadataClause :: T.Text -> T.Text -> T.Text
visibleImportedMetadataClause backendName metadataColumn
    | "postgres" `T.isInfixOf` backendName = postgresVisibleImportedMetadataClause metadataColumn
    | "sqlite" `T.isInfixOf` backendName = sqliteVisibleImportedMetadataClause metadataColumn
    | otherwise = "1=0"

sqliteVisibleImportedMetadataClause :: T.Text -> T.Text
sqliteVisibleImportedMetadataClause metadataColumn =
    "CASE"
        <> " WHEN "
        <> metadataColumn
        <> " IS NULL OR trim("
        <> metadataColumn
        <> ")='' THEN 1"
        <> " WHEN NOT json_valid("
        <> metadataColumn
        <> ") THEN 0"
        <> " ELSE json_type("
        <> metadataColumn
        <> ")='object'"
        <> " AND NOT EXISTS (SELECT 1 FROM json_each("
        <> metadataColumn
        <> ") AS metadata_field WHERE metadata_field.key"
        <> " NOT IN ('ticketUrl','imageUrl','isPublic','currency','budgetCents','_discoveryOwned'))"
        <> " AND (SELECT count(*) FROM json_each("
        <> metadataColumn
        <> "))=(SELECT count(DISTINCT metadata_field.key) FROM json_each("
        <> metadataColumn
        <> ") AS metadata_field)"
        <> " AND (json_type("
        <> metadataColumn
        <> ",'$._discoveryOwned') IS NULL OR json_type("
        <> metadataColumn
        <> ",'$._discoveryOwned')='object')"
        <> sqliteOptionalMetadataType metadataColumn "ticketUrl" "text"
        <> sqliteOptionalMetadataType metadataColumn "imageUrl" "text"
        <> sqliteOptionalMetadataType metadataColumn "currency" "text"
        <> sqliteOptionalIntegralMetadataType metadataColumn "budgetCents"
        <> " AND (json_type("
        <> metadataColumn
        <> ",'$.isPublic') IS NULL OR json_type("
        <> metadataColumn
        <> ",'$.isPublic') IN ('null','true'))"
        <> " END"

sqliteOptionalMetadataType :: T.Text -> T.Text -> T.Text -> T.Text
sqliteOptionalMetadataType metadataColumn fieldName expectedType =
    " AND (json_type("
        <> metadataColumn
        <> ",'$."
        <> fieldName
        <> "') IS NULL OR json_type("
        <> metadataColumn
        <> ",'$."
        <> fieldName
        <> "') IN ('null','"
        <> expectedType
        <> "'))"

sqliteOptionalIntegralMetadataType :: T.Text -> T.Text -> T.Text
sqliteOptionalIntegralMetadataType metadataColumn fieldName =
    " AND ("
        <> fieldType
        <> " IS NULL OR "
        <> fieldType
        <> "='null' OR ("
        <> fieldType
        <> " IN ('integer','real') AND "
        <> sqliteJsonNumberFitsInt64 metadataColumn fieldName
        <> "))"
  where
    fieldPath = "'$." <> fieldName <> "'"
    fieldType = "json_type(" <> metadataColumn <> "," <> fieldPath <> ")"

-- SQLite exposes JSON real numbers as binary doubles, which cannot distinguish
-- every Int64 or preserve large fractional tokens. Parse the original JSON
-- number text into a decimal coefficient and scale so visibility follows
-- Aeson's exact Int decoder at both fractional and 64-bit boundaries.
sqliteJsonNumberFitsInt64 :: T.Text -> T.Text -> T.Text
sqliteJsonNumberFitsInt64 metadataColumn fieldName =
    "EXISTS (WITH number_token(value) AS (SELECT lower("
        <> metadataColumn
        <> "->"
        <> fieldPath
        <> ")), number_parts(value,mantissa,exponent_value) AS (SELECT value,"
        <> "CASE WHEN instr(value,'e')=0 THEN value ELSE substr(value,1,instr(value,'e')-1) END,"
        <> "CASE WHEN instr(value,'e')=0 THEN 0 ELSE CAST(substr(value,instr(value,'e')+1) AS INTEGER) END"
        <> " FROM number_token), scaled_number(value,coefficient,decimal_scale) AS (SELECT value,"
        <> "replace(ltrim(mantissa,'-'),'.',''),"
        <> "(CASE WHEN instr(ltrim(mantissa,'-'),'.')=0 THEN 0 ELSE length(ltrim(mantissa,'-'))"
        <> "-instr(ltrim(mantissa,'-'),'.') END)-exponent_value FROM number_parts),"
        <> " integral_number(value,coefficient,decimal_scale,significant_coefficient) AS (SELECT value,"
        <> "coefficient,decimal_scale,ltrim(coefficient,'0') FROM scaled_number),"
        <> " bounded_number(value,significant_coefficient,integer_digit_count,integer_digits,max_abs) AS (SELECT value,"
        <> "significant_coefficient,length(significant_coefficient)-decimal_scale,"
        <> "CASE WHEN decimal_scale>=0 THEN substr(significant_coefficient,1,length(significant_coefficient)-decimal_scale)"
        <> " ELSE significant_coefficient||substr('0000000000000000000',1,-decimal_scale) END,"
        <> "CASE WHEN substr(value,1,1)='-' THEN '9223372036854775808' ELSE '9223372036854775807' END"
        <> " FROM integral_number WHERE significant_coefficient='' OR decimal_scale<=0 OR decimal_scale"
        <> "<=length(coefficient)-length(rtrim(coefficient,'0'))) SELECT 1 FROM bounded_number"
        <> " WHERE significant_coefficient='' OR integer_digit_count<19 OR (integer_digit_count=19"
        <> " AND integer_digits<=max_abs COLLATE BINARY))"
  where
    fieldPath = "'$." <> fieldName <> "'"

postgresVisibleImportedMetadataClause :: T.Text -> T.Text
postgresVisibleImportedMetadataClause metadataColumn =
    "CASE"
        <> " WHEN "
        <> metadataColumn
        <> " IS NULL OR btrim("
        <> metadataColumn
        <> ")='' THEN TRUE"
        <> " WHEN NOT pg_input_is_valid("
        <> metadataColumn
        <> ",'jsonb') THEN FALSE"
        <> " ELSE jsonb_typeof("
        <> jsonMetadata
        <> ")='object'"
        <> " AND (SELECT count(*) FROM json_each(("
        <> metadataColumn
        <> ")::json))=(SELECT count(DISTINCT metadata_field.key) FROM json_each(("
        <> metadataColumn
        <> ")::json) AS metadata_field)"
        <> " AND NOT EXISTS (SELECT 1 FROM jsonb_object_keys("
        <> jsonMetadata
        <> ") AS metadata_key WHERE metadata_key"
        <> " NOT IN ('ticketUrl','imageUrl','isPublic','currency','budgetCents','_discoveryOwned'))"
        <> " AND (jsonb_typeof("
        <> jsonMetadata
        <> "->'_discoveryOwned') IS NULL OR jsonb_typeof("
        <> jsonMetadata
        <> "->'_discoveryOwned')='object')"
        <> postgresOptionalMetadataType jsonMetadata "ticketUrl" "string"
        <> postgresOptionalMetadataType jsonMetadata "imageUrl" "string"
        <> postgresOptionalMetadataType jsonMetadata "currency" "string"
        <> postgresOptionalIntegralMetadataType jsonMetadata "budgetCents"
        <> " AND (jsonb_typeof("
        <> jsonMetadata
        <> "->'isPublic') IS NULL OR jsonb_typeof("
        <> jsonMetadata
        <> "->'isPublic')='null' OR "
        <> jsonMetadata
        <> "->'isPublic'='true'::jsonb)"
        <> " END"
  where
    jsonMetadata = "(" <> metadataColumn <> ")::jsonb"

postgresOptionalMetadataType :: T.Text -> T.Text -> T.Text -> T.Text
postgresOptionalMetadataType jsonMetadata fieldName expectedType =
    " AND (jsonb_typeof("
        <> jsonMetadata
        <> "->'"
        <> fieldName
        <> "') IS NULL OR jsonb_typeof("
        <> jsonMetadata
        <> "->'"
        <> fieldName
        <> "') IN ('null','"
        <> expectedType
        <> "'))"

postgresOptionalIntegralMetadataType :: T.Text -> T.Text -> T.Text
postgresOptionalIntegralMetadataType jsonMetadata fieldName =
    " AND ("
        <> fieldType
        <> " IS NULL OR "
        <> fieldType
        <> "='null' OR CASE WHEN "
        <> fieldType
        <> "='number' THEN "
        <> numericValue
        <> "=trunc("
        <> numericValue
        <> ") AND "
        <> numericValue
        <> " BETWEEN -9223372036854775808 AND 9223372036854775807 ELSE FALSE END)"
  where
    fieldValue = jsonMetadata <> "->'" <> fieldName <> "'"
    fieldType = "jsonb_typeof(" <> fieldValue <> ")"
    numericValue = "(" <> jsonMetadata <> "->>'" <> fieldName <> "')::numeric"
