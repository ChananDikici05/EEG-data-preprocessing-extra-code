%% Batch filter RELAX-preprocessed EEG data: lowpass 20 Hz
% NB: de highpass (1 Hz) wordt al toegepast binnen RELAX 1 op de
% continue data. Hier hoeft dus alleen nog een lowpass op 20 Hz te
% gebeuren, op de al-geëpochte RELAX 2-output. Controleer wel eerst
% de exacte highpass-cutoff in je RELAX 1-script om dit te bevestigen.
clear;
clc;

% Start EEGLAB
[ALLEEG, EEG, CURRENTSET, ALLCOM] = eeglab;

% =========================
% INSTELLINGEN
% =========================
inputFolder  = 'Pad naar de data na epochen (RELAX 2)';
outputFolder = 'Pad naar nieuwe map voor output;

lowCutoff  = [];   % geen highpass -- al gedaan in RELAX 1
highCutoff = 20;   % lowpass op 20 Hz

if ~exist(outputFolder, 'dir')
    mkdir(outputFolder);
end

files = dir(fullfile(inputFolder, '*.set'));
fprintf('\nFound %d .set files.\n\n', length(files));

nOK = 0;
nFailed = {};

for i = 1:length(files)
    fprintf('Processing %d/%d: %s\n', i, length(files), files(i).name);

    try
        % ---------------------------------
        % Laad dataset
        % ---------------------------------
        EEG = pop_loadset('filename', files(i).name, 'filepath', inputFolder);
        EEG = eeg_checkset(EEG);

        % ---------------------------------
        % Check: is de data epoched, en past het filter erin?
        % Voor een lowpass op 20 Hz is de FIR-orde ruwweg
        % 3.3*srate/5 samples (~330 samples bij 500 Hz) -- dit past
        % ruim binnen een epoch van 2 sec (~1000 samples). Deze check
        % blijft staan als veiligheidsnet, mocht de sample rate of
        % epochlengte afwijken.
        % ---------------------------------
        if EEG.trials > 1
            transitionBW = min(max(highCutoff * 0.25, 2), EEG.srate/2 - highCutoff);
            approxOrder = round(3.3 * EEG.srate / transitionBW);
            if approxOrder > EEG.pnts
                error(['Filterorde (~%d samples) overschrijdt de epochlengte ' ...
                       '(%d samples). Filter kan niet correct op deze ' ...
                       'al-geëpochte data worden toegepast.'], ...
                       approxOrder, EEG.pnts);
            end
        end

        % ---------------------------------
        % Filter: lowpass 20 Hz
        % (highpass 1 Hz is al gedaan in RELAX 1 op continue data)
        % ---------------------------------
        EEG = pop_eegfiltnew(EEG, 'locutoff', lowCutoff, 'hicutoff', highCutoff);
        EEG = eeg_checkset(EEG);

        % ---------------------------------
        % Nieuwe bestandsnaam en opslaan
        % ---------------------------------
        [~, baseName, ~] = fileparts(files(i).name);
        newFileName = [baseName '_1-20Hz.set'];

        EEG = pop_saveset(EEG, 'filename', newFileName, 'filepath', outputFolder);
        fprintf('Saved: %s\n\n', newFileName);
        nOK = nOK + 1;

    catch ME
        fprintf(2, 'FAILED: %s\n  Reason: %s\n\n', files(i).name, ME.message);
        nFailed{end+1} = files(i).name; %#ok<AGROW>
    end
end

fprintf('========================================\n');
fprintf('DONE! %d/%d datasets processed successfully.\n', nOK, length(files));
if ~isempty(nFailed)
    fprintf('Failed files:\n');
    fprintf('  - %s\n', nFailed{:});
end
fprintf('========================================\n');