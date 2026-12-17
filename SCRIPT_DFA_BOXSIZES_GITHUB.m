%% COMMON DFA WINDOW – één groep, Fz/Cz/Pz, epochs op 2/5e en 4/5e van het bestand

%% --- Input folder ---
DATA_DIR = 'Pad naar de gefilterde data, met epochs voor DFA';   % AANPASSEN voor EO of EC

DETRENDORD      = 2;
TARGET_CHANNELS = {'Fz', 'Fp1', 'F8'};
BOX_SIZES_SAMPLES = unique(round(logspace(log10(50), log10(1000), 50)));
MIN_POINTS      = 10;
SAVE_DPI        = 300;

%% ========== COLLECT ALL FILES ==========

files = dir(fullfile(DATA_DIR, '*.set'));
fprintf('Gevonden: %d bestanden in %s\n', numel(files), DATA_DIR);
assert(numel(files) > 0, 'Geen .set bestanden gevonden.');

nFiles = numel(files);
nBoxes = numel(BOX_SIZES_SAMPLES);
logS   = log10(double(BOX_SIZES_SAMPLES(:)'));

%% ========== STEP 1: DFA curves voor Fz/Fp1/F8, epochs op 2/5e en 4/5e ==========

fprintf('\n=== STEP 1: DFA curves berekenen ===\n');

all_logF  = nan(0, nBoxes);
all_valid = false(0, nBoxes);

for i = 1:nFiles
    setPath = fullfile(files(i).folder, files(i).name);
    [~, baseName, ~] = fileparts(setPath);
    fprintf('\n[%d/%d] %s\n', i, nFiles, baseName);

    EEG = pop_loadset(setPath);

    n_epochs = EEG.trials;
    if n_epochs < 1
        warning('Geen epochs gevonden in %s, overgeslagen.', baseName);
        continue;
    end

    % Bepaal welke epochs: op 2/5e en 4/5e van het bestand
    use_epochs = get_target_epochs(n_epochs);

    for ch_name = TARGET_CHANNELS
        [chanIdx, chanLabel] = pick_channel(EEG, ch_name{1});

        for ep = use_epochs
            if ndims(EEG.data) == 3
                ts = double(squeeze(EEG.data(chanIdx, :, ep)))';
            else
                warning('Data niet geepocheerd voor %s, overgeslagen.', baseName);
                continue;
            end

            % Vervang NaN/Inf met gemiddelde
            bad = ~isfinite(ts);
            if any(bad)
                mu = mean(ts(~bad));
                if isempty(mu), mu = 0; end
                ts(bad) = mu;
            end

            try
                [~, logF_tmp, ~, ~] = dfa_loglog(ts, DETRENDORD, BOX_SIZES_SAMPLES);
            catch ME
                warning('DFA mislukt voor %s ch=%s ep=%d: %s', baseName, chanLabel, ep, ME.message);
                continue;
            end

           if numel(logF_tmp) == nBoxes
    all_logF(end+1, :)  = logF_tmp(:)';
    all_valid(end+1, :) = isfinite(logF_tmp(:)');
else
    % Maak een lege rij aan en vul in waar mogelijk
    tmp_row = nan(1, nBoxes);
    n_use = min(numel(logF_tmp), nBoxes);
    tmp_row(1:n_use) = logF_tmp(1:n_use);
    all_logF(end+1, :)  = tmp_row;
    all_valid(end+1, :) = isfinite(tmp_row);
end
        end
    end

    fprintf('  klaar (%d kanalen x %d epochs)\n', numel(TARGET_CHANNELS), numel(use_epochs));
end

nCurves = size(all_logF, 1);
fprintf('\nTotaal DFA-curves verzameld: %d\n', nCurves);
assert(nCurves > 0, 'Geen geldige DFA-curves berekend.');

%% ========== STEP 2: Zoek beste gemeenschappelijke venster ==========

fprintf('\n=== STEP 2: Beste gemeenschappelijke venster zoeken ===\n');

bestMeanR2 = -Inf;
best_i1    = 1;
best_i2    = nBoxes;

totalCombos = 0;
for i1 = 1:(nBoxes - MIN_POINTS + 1)
    totalCombos = totalCombos + numel((i1 + MIN_POINTS - 1):nBoxes);
end
comboCount = 0;
tStep2 = tic;

for i1 = 1:(nBoxes - MIN_POINTS + 1)
    for i2 = (i1 + MIN_POINTS - 1):nBoxes
        comboCount = comboCount + 1;
        idx = i1:i2;
        x   = logS(idx);

        R2_vec = nan(nCurves, 1);
        for f = 1:nCurves
            mask = all_valid(f, idx);
            if nnz(mask) < 2; continue; end
            xf = x(mask);
            yf = all_logF(f, idx);
            yf = yf(mask);
            p    = polyfit(xf, yf, 1);
            yfit = polyval(p, xf);
            SSres = sum((yf - yfit).^2);
            SStot = sum((yf - mean(yf)).^2);
            if SStot > 0
                R2_vec(f) = 1 - SSres/SStot;
            end
        end

        good = isfinite(R2_vec);
        if nnz(good) < 1; continue; end
        meanR2 = mean(R2_vec(good));

        if meanR2 > bestMeanR2
            bestMeanR2 = meanR2;
            best_i1    = i1;
            best_i2    = i2;
        end

        % Voortgang elke 50 combinaties
        if mod(comboCount, 50) == 0 || comboCount == totalCombos
            elapsed   = toc(tStep2);
            remaining = (elapsed / comboCount) * (totalCombos - comboCount);
            fprintf('  Combinatie %d/%d | Verstreken: %s | Resttijd: %s\n', ...
                comboCount, totalCombos, ...
                duration(0,0,elapsed,'Format','hh:mm:ss'), ...
                duration(0,0,remaining,'Format','hh:mm:ss'));
        end
    end
end

commonIdx      = best_i1:best_i2;
common_min_box = BOX_SIZES_SAMPLES(best_i1);
common_max_box = BOX_SIZES_SAMPLES(best_i2);

fprintf('\n>>> GEMEENSCHAPPELIJK VENSTER:\n');
fprintf('    Box sizes: %d–%d samples (indices %d–%d)\n', common_min_box, common_max_box, best_i1, best_i2);
fprintf('    log10 range: %.3f–%.3f\n', logS(best_i1), logS(best_i2));
fprintf('    Gemiddelde R^2 over %d curves: %.3f\n', nCurves, bestMeanR2);
fprintf('    STEP 2 klaar in %s\n\n', duration(0,0,toc(tStep2),'Format','hh:mm:ss'));

%% ========== STEP 3: Bereken H per subject in gemeenschappelijk venster ==========

fprintf('\n=== STEP 3: H berekenen per subject ===\n');

results = struct('subject', {}, 'channel', {}, 'epoch', {}, 'H', {}, 'R2', {});
tStep3 = tic;

for i = 1:nFiles
    setPath = fullfile(files(i).folder, files(i).name);
    [~, baseName, ~] = fileparts(setPath);
    fprintf('\n[%d/%d] %s\n', i, nFiles, baseName);

    EEG = pop_loadset(setPath);
    n_epochs = EEG.trials;
    use_epochs = get_target_epochs(n_epochs);

    for ch_name = TARGET_CHANNELS
        [chanIdx, chanLabel] = pick_channel(EEG, ch_name{1});

        for ep = use_epochs
            ts = double(squeeze(EEG.data(chanIdx, :, ep)))';

            bad = ~isfinite(ts);
            if any(bad)
                mu = mean(ts(~bad));
                if isempty(mu), mu = 0; end
                ts(bad) = mu;
            end

           try
                [logS_full, logF_full, ~, ~] = dfa_loglog(ts, DETRENDORD, BOX_SIZES_SAMPLES);
            catch
                continue;
            end

            if numel(logF_full) < max(commonIdx)
                warning('logF_full te kort voor %s ch=%s ep=%d, overgeslagen.', baseName, chanLabel, ep);
                continue;
            end

            x = logS_full(commonIdx);
            y = logF_full(commonIdx);
            mask = isfinite(x) & isfinite(y);
            if nnz(mask) < 2; continue; end

            p  = polyfit(x(mask), y(mask), 1);
            H  = p(1);
            yh = polyval(p, x(mask));
            SSres = sum((y(mask) - yh).^2);
            SStot = sum((y(mask) - mean(y(mask))).^2);
            R2 = 1 - SSres/SStot;

            results(end+1) = struct( ...
                'subject', baseName, ...
                'channel', chanLabel, ...
                'epoch',   ep, ...
                'H',       H, ...
                'R2',      R2); %#ok<AGROW>
        end
    end

    elapsed   = toc(tStep3);
    remaining = (elapsed / i) * (nFiles - i);
    fprintf('  klaar | Verstreken: %s | Resttijd: %s\n', ...
        duration(0,0,elapsed,'Format','hh:mm:ss'), ...
        duration(0,0,remaining,'Format','hh:mm:ss'));
end

%% ========== OPSLAAN ==========

resultsTbl = struct2table(results);
outCSV = fullfile(DATA_DIR, 'DFA_H_Fz_Fp1_F8_commonWindow.csv');
writetable(resultsTbl, outCSV);
fprintf('\n[OK] Resultaten opgeslagen: %s\n', outCSV);
fprintf('\nKlaar. Gemeenschappelijk venster: %d–%d samples (log10=%.3f–%.3f)\n', ...
    common_min_box, common_max_box, logS(best_i1), logS(best_i2));

%% ==================== HELPER FUNCTIONS ====================

function use_epochs = get_target_epochs(n_epochs)
% Kiest 2 epochs: één op 2/5e en één op 4/5e van het bestand.
% Wordt geklemd tussen 1 en n_epochs, en gedupliceerd verwijderd
% (bv. als n_epochs heel klein is en beide op hetzelfde epochnummer uitkomen).
ep1 = round(2 * n_epochs / 5);
ep2 = round(4 * n_epochs / 5);
ep1 = max(1, min(n_epochs, ep1));
ep2 = max(1, min(n_epochs, ep2));
use_epochs = unique([ep1, ep2]);
end

function [chanIdx, label] = pick_channel(EEG, target)
chanIdx = 1;
label   = '1';
labels = [];
if isfield(EEG, 'chanlocs') && ~isempty(EEG.chanlocs)
    try
        labels = string({EEG.chanlocs.labels});
    catch
        labels = [];
    end
end
nChan = size(EEG.data, 1);
if exist('target','var') && ~isempty(target)
    if isnumeric(target) && isfinite(target) && target>=1 && target<=nChan
        chanIdx = round(target);
        if ~isempty(labels)
            label = char(labels(chanIdx));
        else
            label = num2str(chanIdx);
        end
        return;
    end
    if ischar(target) || (isstring(target) && isscalar(target))
        tgt = char(string(target));
        if ~isempty(labels)
            idx = find(strcmpi(labels, tgt), 1, 'first');
            if ~isempty(idx)
                chanIdx = idx;
                label   = char(labels(idx));
                return;
            end
        end
        num = sscanf(tgt, '%d');
        if ~isempty(num) && isfinite(num) && num>=1 && num<=nChan
            chanIdx = num;
            if ~isempty(labels)
                label = char(labels(chanIdx));
            else
                label = num2str(chanIdx);
            end
            return;
        end
    end
end
if ~isempty(labels)
    label = char(labels(1));
else
    label = '1';
end
end

function [logS, logF, H, R2] = dfa_loglog(ts, detrend_order, box_sizes_samples)
y = cumsum(ts - mean(ts));
box_sizes = unique(box_sizes_samples(:));
box_sizes = box_sizes(isfinite(box_sizes) & box_sizes > 0);
if numel(box_sizes) < 2
    error('dfa_loglog:NeedScales', 'Minimaal 2 box sizes nodig.');
end
total_span = numel(y);
% Verwijder box sizes die groter zijn dan de tijdreeks
box_sizes = box_sizes(box_sizes < total_span);
if numel(box_sizes) < 2
    error('dfa_loglog:TooShort', 'Tijdreeks te kort voor de opgegeven box sizes.');
end
nbox = floor(total_span ./ box_sizes);
logfluc = nan(numel(box_sizes), 1);
for k = 1:numel(box_sizes)
    B = box_sizes(k);
    m = nbox(k);
    if m < 1; continue; end
    leftover = total_span - B*m;
    start = 1 + floor(leftover/2);
    ibounds = start + (0:m)*B;
    ibeg = ibounds(1:m);
    iend = ibounds(2:m+1) - 1;
    sumsq = 0;
    nres  = 0;
    for b = 1:m
        segx = ibeg(b):iend(b);
        segy = y(segx);
        segy = reshape(segy, 1, []);   % forceer rijvector: voorkomt impliciete
                                        % rij/kolom-broadcasting tegen polyval-output
        if numel(segx) <= (detrend_order + 1); continue; end
        [p,~,mu] = polyfit(segx, segy, detrend_order);
        res = segy - polyval(p, segx, [], mu);
        sumsq = sumsq + sum(res.^2);
        nres  = nres + numel(res);
    end
    if nres == 0
        logfluc(k) = NaN;
    else
        logfluc(k) = 0.5 * log10(sumsq / nres);
    end
end
logS = log10(double(box_sizes));
fin  = isfinite(logS) & isfinite(logfluc);
if nnz(fin) < 2
    H = NaN; R2 = NaN; logF = logfluc(:); return;
end
p = polyfit(logS(fin), logfluc(fin), 1);
H = p(1);
yfit = polyval(p, logS(fin));
SSres = sum((logfluc(fin) - yfit).^2);
SStot = sum((logfluc(fin) - mean(logfluc(fin))).^2);
R2 = 1 - SSres/SStot;
logF = logfluc(:);
end