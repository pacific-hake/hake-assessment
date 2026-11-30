REM Get pacfin catch from PACFIN_MARTS.COMPREHENSIVE_FT table, which includes research catch
SELECT   cft.AGENCY_CODE,
         cft.LANDING_YEAR,
         cft.LANDING_MONTH,
         cft.FLEET_CODE,
         cft.PACFIN_GROUP_GEAR_CODE,
         cft.VESSEL_ID,
         SUM(round_weight_lbs) AS LBS,
         SUM(round_weight_mtons) as RMT
FROM    pacfin_marts.comprehensive_ft cft
WHERE
        cft.PACFIN_YEAR >= &beginyr AND
        cft.PACFIN_YEAR <= &endyr AND
        cft.PACFIN_SPECIES_CODE = upper(&sp) AND
        cft.COUNCIL_CODE = 'P'
 GROUP BY  cft.AGENCY_CODE,
           cft.LANDING_YEAR,
           cft.LANDING_MONTH,
           cft.FLEET_CODE,
           cft.PACFIN_GROUP_GEAR_CODE,
           cft.VESSEL_ID;
