%% ===================== BATCH DFA FOR EEG (EEGLAB + DFluC) =====================
clc; close all; clearvars;

%% --------------------- CONFIGURE PATHS ---------------------------------------
eeglabPath = 'Pad naar eeglab package';
dflucPath  = 'Pad naar DFluC-master';

addpath(eeglabPath);
addpath(genpath(dflucPath));
try
    eeglab nogui;
catch
    eeglab;
end

%% --------------------- CHECK DFA FUNCTION IS FOUND ----------------------------
dfaCheck = which('dfa');
if isempty(dfaCheck)
    error(['Kan de functie ''dfa'' niet vinden op het pad. Controleer of dflucPath ' ...
           'correct is ingesteld en of dfa.m daadwerkelijk in die map (of submap) staat: %s'], dflucPath);
else
    fprintf('[OK] dfa() gevonden op: %s\n', dfaCheck);
end

%% --------------------- CUSTOM DFA BOX SIZES ----------------------------------
% Log-spaced box sizes from 60 to 1000 samples (log10 = 1.756 to 3.000)
% at 500 Hz sampling rate.
nScales   = 20;  % number of scales - adjust if you want finer/coarser resolution
dfaScales = unique(round(logspace(log10(60), log10(1000), nScales)));

%% --------------------- INPUT/OUTPUT FOLDERS ----------------------------------
ioPairs = { ...
    'Pad naar ogen dicht data DFA gefilterd en met epochs', ...
    'Pad naar de uitkomstmap van DFA'; ...
    'Pad naar ogen open data DFFA gefilterd en met epochs', ...
    'Pad naar de uitkomstmap van DFA' ...
    };
folderLabels = {'EyesClosed','EyesOpen'};
filePattern  = '*.set';

%% --------------------- ELECTRODE LIST (TARGET ORDER) -------------------------
masterElectrodeList = string([ ...
"Fp1" "Fz" "F3" "F7" "FT9" "FC5" "FC1" "C3" "T3" "TP9" "CP5" "CP1" "Pz" "P3" "P7" "O1" ...
"Oz" "O2" "P4" "P8" "TP10" "CP6" "CP2" "Cz" "C4" "T4" "FT10" "FC6" "FC2" "F4" "F8" "Fp2" ...
"AF7" "AF3" "AFz" "F1" "F5" "FT7" "FC3" "FCz" "C1" "C5" "TP7" "CP3" "P1" "P5" "PO7" "PO3" ...
"POz" "PO4" "PO8" "P6" "P2" "CP4" "TP8" "C6" "C2" "FC4" "FT8" "F6" "F2" "AF4" "AF8"]);

%% --------------------- OPTIONAL: PARALLEL EXECUTION --------------------------
useParallel = false;
if useParallel && isempty(gcp('nocreate'))
    parpool('IdleTimeout', 240);
end

%% --------------------- MAIN LOOP OVER FOLDERS --------------------------------
indexRows = {};

for f = 1:size(ioPairs,1)
    inDir  = ioPairs{f,1};
    outDir = ioPairs{f,2};

    if ~exist(inDir, 'dir')
        warning('Input folder not found: %s (skipping)', inDir);
        continue;
    end
    if ~exist(outDir, 'dir'); mkdir(outDir); end

    errLog = fullfile(outDir, 'DFA_error_log.txt');
    if exist(errLog,'file'); delete(errLog); end

    d = dir(fullfile(inDir, filePattern));
    if isempty(d)
        fprintf('[%s] No .set found in %s\n', datestr(now), inDir);
        continue;
    end
    fprintf('\n====== Processing folder: %s (%d files) ======\n', inDir, numel(d));

    fileIdx = 1:numel(d);
    if useParallel
        parfor k = fileIdx
            process_one_set(d(k), folderLabels{f}, outDir, masterElectrodeList, errLog, dfaScales, indexRows); %#ok<PFBNS>
        end
    else
        for k = fileIdx
            indexRows = process_one_set(d(k), folderLabels{f}, outDir, masterElectrodeList, errLog, dfaScales, indexRows);
        end
    end
end

%% --------------------- WRITE SUMMARY CSV -------------------------------------
if ~isempty(indexRows)
    indexTbl = cell2table(indexRows, ...
        'VariableNames', {'InputFolder','SetFile','OutputMat','nEpochs','nChannelsRequested','nChannelsPresent','MissingLabelsCount','DateRun'});
    outCsv = fullfile(fileparts(ioPairs{1,2}), 'DFA_master_index.csv');
    try
        writetable(indexTbl, outCsv);
        fprintf('\n[OK] Wrote index: %s\n', outCsv);
    catch ME
        warning('Could not write index CSV: %s', ME.message);
    end
end

fprintf('\n=== Done. Check DFA output folders for results. ===\n');

%% --------------------- LOCAL FUNCTION ----------------------------------------
function indexRows = process_one_set(Dentry, folderName, outDir, masterElectrodeList, errLog, dfaScales, indexRows)

    try
        inFile = fullfile(Dentry.folder, Dentry.name);
        [~, baseName, ~] = fileparts(inFile);
        outFile = fullfile(outDir, ['DFA_master_' baseName '.mat']);

        if exist(outFile, 'file')
            fprintf('  [OVERWRITE] Bestand bestaat al, wordt vervangen: %s\n', outFile);
        end

        fprintf('  -> Loading: %s\n', inFile);
        EEGset = pop_loadset('filename', Dentry.name, 'filepath', Dentry.folder);

        EEGft = eeglab2fieldtrip(EEGset, 'raw', 'none');

        presentLabels  = string(EEGft.label(:)');
        [isIn, idxMap] = ismember(masterElectrodeList, presentLabels);
        missingLabels  = masterElectrodeList(~isIn);

        nEpochs  = numel(EEGft.trial);
        nWanted  = numel(masterElectrodeList);

        masterDFAExponentCell = cell(nWanted, nEpochs);

        for e = 1:nEpochs
            if mod(e,10)==0 || e==1
                fprintf('     Epoch %d/%d...\n', e, nEpochs);
            end
            thisEpoch = EEGft.trial{e};  % [channels x samples]

            % Safety check: epoch must be at least as long as max DFA scale
            if size(thisEpoch,2) < max(dfaScales)
                masterDFAExponentCell(:,e) = {NaN};
                continue;
            end

            for c = 1:nWanted
                chIdx = idxMap(c);
                if chIdx > 0
                    ts  = double(thisEpoch(chIdx, :));
                    ts  = ts - mean(ts);
                    its = cumsum(ts);
                    try
                        % Use log-spaced DFA scales (57-1000 samples)
                        H = dfa(its, [], [], [], dfaScales);
                        masterDFAExponentCell{c,e} = H;
                    catch dfaErr
                        masterDFAExponentCell{c,e} = NaN;
                        warning('DFA error at epoch %d, chan %s: %s', e, masterElectrodeList(c), dfaErr.message);
                    end
                else
                    masterDFAExponentCell{c,e} = NaN;
                end
            end
        end
% --------------------- GEMIDDELDE HURST EXPONENT ------------------------------
H_mat = cell2mat(masterDFAExponentCell);  % nWanted x nEpochs

% Whole-scalp: gemiddeld over kanalen per epoch, en over epochs per participant
wholeScalp_perEpoch    = mean(H_mat, 1, 'omitnan');           % 1 x nEpochs
wholeScalp_participant = mean(wholeScalp_perEpoch, 'omitnan'); % scalar

% Frontaal (zelfde electrode-set als bij PermEn/SampEn)
frontalLabels = ["F7","Fp1","Fp2","F8","F3","Fz","F4"];
[~, frontalIdx] = ismember(frontalLabels, masterElectrodeList);
frontalIdx = frontalIdx(frontalIdx > 0);

frontal_perEpoch    = mean(H_mat(frontalIdx, :), 1, 'omitnan');   % 1 x nEpochs
frontal_participant = mean(frontal_perEpoch, 'omitnan');          % scalar

        dateRun = datestr(now, 'yyyy-mm-dd HH:MM:SS');
        fileName = Dentry.name;

        % Save the scales actually used
        dfa_boxSizes = dfaScales;  %#ok<NASGU>

        save(outFile, 'masterDFAExponentCell', 'masterElectrodeList', ...
              'presentLabels', 'missingLabels', 'nEpochs', ...
              'folderName', 'fileName', 'dateRun', 'dfa_boxSizes', ...
              'wholeScalp_perEpoch', 'wholeScalp_participant', ...
              'frontal_perEpoch', 'frontal_participant', '-v7.3');

        fprintf('  [OK] Saved: %s\n', outFile);

        indexRows(end+1, :) = {folderName, fileName, outFile, nEpochs, numel(masterElectrodeList), numel(presentLabels), numel(missingLabels), dateRun}; %#ok<AGROW>

        clear EEGset EEGft masterDFAExponentCell presentLabels missingLabels idxMap isIn

    catch ME
        fprintf(2, '  [ERROR] %s\n', ME.message);
        fid = fopen(errLog,'a');
        if fid~=-1
            fprintf(fid, '[%s] File: %s\n  %s\n\n', datestr(now), fullfile(Dentry.folder, Dentry.name), getReport(ME, 'extended', 'hyperlinks', 'off'));
            fclose(fid);
        end
    end
end