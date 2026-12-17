%% ===================== ENTROPY SUMMARY EXPORT (PermEn & SampEn, links/rechts-frontaal) ====
clc; clearvars;

%% --------------------- INPUT: ENTROPY OUTPUT BESTANDEN (EC) -------------------
permEnFile = 'Pad naar de entropy waarden per participant, per elektrode';
sampEnFile = 'Pad naar de permutation entropy waarden per participant, per elektrode';

%% --------------------- ELEKTRODEGROEPEN (zelfde als in Hurst-script) ----------
leftFrontalElectrodes  = {'Fp1','F3','F7'};
rightFrontalElectrodes = {'Fp2','F4','F8'};

%% --------------------- BESTANDEN INLADEN ---------------------------------------
if ~isfile(permEnFile)
    error('Bestand niet gevonden: %s', permEnFile);
end
if ~isfile(sampEnFile)
    error('Bestand niet gevonden: %s', sampEnFile);
end

permEnTbl = readtable(permEnFile);
sampEnTbl = readtable(sampEnFile);

fprintf('PermEn: %d rijen, %d kolommen ingeladen uit %s\n', ...
    height(permEnTbl), width(permEnTbl), permEnFile);
fprintf('SampEn: %d rijen, %d kolommen ingeladen uit %s\n', ...
    height(sampEnTbl), width(sampEnTbl), sampEnFile);

%% --------------------- GEMIDDELDEN BEREKENEN PER MAAT ---------------------------
[permEn_LeftFrontalMean, permEn_RightFrontalMean] = ...
    compute_frontal_means_row(permEnTbl, leftFrontalElectrodes, rightFrontalElectrodes);

[sampEn_LeftFrontalMean, sampEn_RightFrontalMean] = ...
    compute_frontal_means_row(sampEnTbl, leftFrontalElectrodes, rightFrontalElectrodes);

%% --------------------- PARTICIPANTNUMMER (o.b.v. 'Row'-kolom) -------------------
% We gaan ervan uit dat 'Row' in beide bestanden hetzelfde participantnummer/
% dezelfde volgorde representeert. Controleer dit voordat we combineren.
if ~ismember('Row', permEnTbl.Properties.VariableNames) || ...
   ~ismember('Row', sampEnTbl.Properties.VariableNames)
    error('Kolom ''Row'' ontbreekt in één van beide bestanden.');
end

if height(permEnTbl) ~= height(sampEnTbl) || ~isequal(permEnTbl.Row, sampEnTbl.Row)
    warning(['De ''Row''-waarden in PermEn_EC.xlsx en SampEn_EC.xlsx komen niet (volledig) overeen. ' ...
             'De twee bestanden worden op ''Row'' gekoppeld; rijen zonder match in beide ' ...
             'bestanden worden weggelaten.']);
end

%% --------------------- TABELLEN OPBOUWEN EN KOPPELEN -----------------------------
permEnSummary = table(permEnTbl.Row, permEn_LeftFrontalMean, permEn_RightFrontalMean, ...
    'VariableNames', {'Participant','LeftFrontalMean_PermEn_Fp1_F3_F7','RightFrontalMean_PermEn_Fp2_F4_F8'});

sampEnSummary = table(sampEnTbl.Row, sampEn_LeftFrontalMean, sampEn_RightFrontalMean, ...
    'VariableNames', {'Participant','LeftFrontalMean_SampEn_Fp1_F3_F7','RightFrontalMean_SampEn_Fp2_F4_F8'});

summaryTbl = innerjoin(permEnSummary, sampEnSummary, 'Keys', 'Participant');

% Sorteren op participantnummer
summaryTbl = sortrows(summaryTbl, 'Participant');

%% --------------------- EXPORTEREN ------------------------------------------------
% Output wegschrijven naar de gezamenlijke 'Entropy outcomes'-map (één niveau
% boven de aparte PermEn/SampEn-submappen)
outputDir = fileparts(fileparts(permEnFile));
outXlsx = fullfile(outputDir, 'Entropy_Frontaal_LR_summary.xlsx');

try
    writetable(summaryTbl, outXlsx);
    fprintf('\n[OK] Samenvatting weggeschreven naar: %s\n', outXlsx);
catch ME
    warning('Kon Excel-bestand niet wegschrijven: %s', ME.message);
end

%% --------------------- LOCAL FUNCTIONS --------------------------------------------
function [leftMean, rightMean] = compute_frontal_means_row(tbl, leftElecs, rightElecs)
    % Bereken per rij het gemiddelde over de opgegeven elektroden
    leftCols  = ismember(tbl.Properties.VariableNames, leftElecs);
    rightCols = ismember(tbl.Properties.VariableNames, rightElecs);

    if sum(leftCols) ~= numel(leftElecs)
        missing = setdiff(leftElecs, tbl.Properties.VariableNames);
        error('Links-frontale elektrode(n) niet gevonden: %s', strjoin(missing, ', '));
    end
    if sum(rightCols) ~= numel(rightElecs)
        missing = setdiff(rightElecs, tbl.Properties.VariableNames);
        error('Rechts-frontale elektrode(n) niet gevonden: %s', strjoin(missing, ', '));
    end

    leftMean  = mean(tbl{:, leftCols}, 2, 'omitnan');
    rightMean = mean(tbl{:, rightCols}, 2, 'omitnan');
end