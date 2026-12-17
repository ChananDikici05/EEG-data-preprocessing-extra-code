%% Resting State EEG – Permutation Entropy per kanaal (EO & EC)
%
%  Vereisten:
%    - EntropyHub toolbox  (MATLAB Add-On Explorer of File Exchange)
%    - EEGLAB              (voor pop_loadset)
%
%  Verwachte mapstructuur:
%    base_dir/
%      EO filtered/   → sub01_EO.set + .fdt, sub02_EO.set ...
%      EC filtered/   → sub01_EC.set + .fdt, sub02_EC.set ...
%
%  Output:
%    results_dir/PermEn_EO.xlsx  |  PermEn_EC.xlsx
%    results_dir/PermEn_EO.mat   |  PermEn_EC.mat
%      → rijen = subjects, kolommen = kanalen
%
%  Parameters (standaard voor EEG):
%    m = 3  (embedding dimensie / order), tau = 1
%    (PermEn heeft geen tolerantieparameter r)

clear; clc;

%% ── 1. PADEN INSTELLEN ───────────────────────────────────────────────────
base_dir    = 'Pad naar de gefilterde data met epochs voor entropy';

data_dir_EO = fullfile(base_dir, 'EO FIL EN EX');     % map met EO .set bestanden
data_dir_EC = fullfile(base_dir, 'EC FIL EN EX');     % map met EC .set bestanden

results_dir = fullfile(base_dir, 'Pad om de uitkomstmaten op te slaan');   % map voor resultaten
eeglab_path = 'Pad naar eeglab';           % pad naar EEGLAB hoofdmap

% Voeg EEGLAB toe aan pad als dat nog niet gedaan is
if ~exist('pop_loadset', 'file')
    addpath(genpath(eeglab_path));
    eeglab nogui;
end

%% ── 2. PARAMETERS ────────────────────────────────────────────────────────
m        = 3;     % embedding dimensie (order)
tau      = 1;     % tijdsvertraging (samples)

frontale_kanalen = {'F7', 'Fp1', 'Fp2', 'F8', 'F3', 'Fz', 'F4'};

%% ── 3. BESTANDEN ZOEKEN ──────────────────────────────────────────────────
files_EO = dir(fullfile(data_dir_EO, '*.set'));
files_EC = dir(fullfile(data_dir_EC, '*.set'));

fprintf('Gevonden: %d EO-bestanden, %d EC-bestanden\n', ...
    numel(files_EO), numel(files_EC));

if isempty(files_EO) || isempty(files_EC)
    error('Geen .set bestanden gevonden. Controleer data_dir_EO en data_dir_EC.');
end

%% ── 4. HOOFDFUNCTIE: PERMEN BEREKENEN ───────────────────────────────────
% Verwerk beide condities in een loop
condities = {'EO', 'EC'};
files_per_conditie = {files_EO, files_EC};
datadir_per_conditie = {data_dir_EO, data_dir_EC};

for c = 1:2
    conditie = condities{c};
    files    = files_per_conditie{c};
    cur_data_dir = datadir_per_conditie{c};
    n_subs   = numel(files);

    fprintf('\n===== Conditie: %s (%d subjects) =====\n', conditie, n_subs);

    % Pre-alloceer resultaatmatrix (vul na eerste subject)
    PermEn_all  = [];    % [n_subs x n_kanalen]
    subject_ids = {};

    for s = 1:n_subs
        fname = files(s).name;
        fpath = fullfile(cur_data_dir, fname);

        % Subject-ID uit bestandsnaam halen (bijv. MECS_004)
        sub_id = regexp(fname, 'MECS_\d+', 'match', 'once');
        subject_ids{s} = sub_id;

        fprintf('  [%d/%d] %s ... ', s, n_subs, sub_id);

        %% Laad EEG
        try
            EEG = pop_loadset('filename', fname, 'filepath', cur_data_dir);
        catch ME
            warning('Laden mislukt voor %s: %s', fname, ME.message);
            continue
        end

        n_kanalen = EEG.nbchan;
        n_epochs  = EEG.trials;
        % EEG.data formaat: [kanalen x tijdspunten x epochs]

        if n_epochs < 1
            warning('Geen epochs gevonden in %s, overgeslagen.', fname);
            continue
        end

        %% Pre-alloceer voor dit subject
        PermEn_sub = NaN(n_kanalen, n_epochs);

        %% PermEn per kanaal per epoch
        for ch = 1:n_kanalen
            for ep = 1:n_epochs
                sig = squeeze(EEG.data(ch, :, ep))';  % kolomvector

                try
                    [Perm, Pnorm] = PermEn(sig, 'm', m, 'tau', tau);
                    PermEn_sub(ch, ep) = Pnorm(end);   % genormaliseerde waarde voor m (0-1)
                catch
                    % epoch bevat NaN of te kort, sla over
                end
            end
        end

        % Gemiddelde over epochs per kanaal (negeer NaN)
        PermEn_mean_sub = mean(PermEn_sub, 2, 'omitnan')';  % 1 x n_kanalen

        % Sla op in resultaatmatrix
        if isempty(PermEn_all)
            PermEn_all = NaN(n_subs, n_kanalen);
        end
        PermEn_all(s, :) = PermEn_mean_sub;

        fprintf('klaar (%d epochs, %d kanalen)\n', n_epochs, n_kanalen);
    end

    %% Check of er überhaupt iets is geladen
    if isempty(PermEn_all) || ~exist('EEG', 'var')
        warning('Geen (geldige) bestanden geladen voor conditie %s, sla deze conditie over.', conditie);
        continue
    end

    %% Kanaallabels ophalen van laatste geladen EEG
    ch_labels = {EEG.chanlocs.labels};

    %% Gemiddelde entropie per subject (over alle kanalen)
    PermEn_per_subject = mean(PermEn_all, 2, 'omitnan');  % 1 waarde per subject

    %% Gemiddelde entropie frontale kanalen per subject
    frontaal_idx = find(ismember(ch_labels, frontale_kanalen));

    if isempty(frontaal_idx)
        warning('Geen frontale kanalen gevonden in ch_labels, frontale gemiddelde overgeslagen.');
        PermEn_frontaal = NaN(n_subs, 1);
    else
        PermEn_frontaal = mean(PermEn_all(:, frontaal_idx), 2, 'omitnan');
    end

    %% ── 5. OPSLAAN ───────────────────────────────────────────────────────
    if ~exist(results_dir, 'dir')
        mkdir(results_dir);
    end

    % .mat opslaan
    mat_file = fullfile(results_dir, sprintf('PermEn_%s.mat', conditie));
    save(mat_file, 'PermEn_all', 'PermEn_per_subject', 'PermEn_frontaal', 'subject_ids', 'ch_labels', ...
        'm', 'tau', 'conditie');
    fprintf('\nOpgeslagen: %s\n', mat_file);

    % .xlsx opslaan (rijen = subjects, kolommen = kanalen)
    xlsx_file = fullfile(results_dir, sprintf('PermEn_%s.xlsx', conditie));
    T = array2table(PermEn_all, ...
        'RowNames',    subject_ids, ...
        'VariableNames', ch_labels);
    writetable(T, xlsx_file, 'WriteRowNames', true);
    fprintf('Opgeslagen: %s\n', xlsx_file);

    % per-subject samenvatting opslaan
    T_subjectMean = table(subject_ids', PermEn_per_subject, PermEn_frontaal, ...
        'VariableNames', {'Subject', 'PermEn_mean', 'PermEn_frontaal_mean'});
    writetable(T_subjectMean, fullfile(results_dir, sprintf('PermEn_%s_per_subject.xlsx', conditie)));
    fprintf('Opgeslagen: %s\n', fullfile(results_dir, sprintf('PermEn_%s_per_subject.xlsx', conditie)));

    %% ── 6. SNELLE VISUALISATIE ───────────────────────────────────────────
    figure('Name', sprintf('PermEn – %s', conditie), 'Color', 'w');

    mean_per_ch = mean(PermEn_all, 1, 'omitnan');
    sem_per_ch  = std(PermEn_all, 0, 1, 'omitnan') / sqrt(n_subs);

    subplot(2,1,1);
    bar(mean_per_ch, 'FaceColor', [0.2 0.5 0.8]);
    hold on;
    errorbar(1:n_kanalen, mean_per_ch, sem_per_ch, 'k.', 'LineWidth', 1);
    xticks(1:n_kanalen);
    xticklabels(ch_labels);
    xtickangle(45);
    ylabel('Permutation Entropy (gem \pm SEM)');
    title(sprintf('Resting State EEG – PermEn per kanaal [%s]', conditie));
    grid on;

    subplot(2,1,2);
    histogram(PermEn_all(:), 20, 'FaceColor', [0.2 0.5 0.8], 'EdgeColor', 'w');
    xlabel('Permutation Entropy');
    ylabel('Frequentie');
    title(sprintf('Verdeling PermEn over subjects & kanalen [%s]', conditie));
    grid on;

    saveas(gcf, fullfile(results_dir, sprintf('PermEn_%s_plot.png', conditie)));
end

fprintf('\n✓ Klaar! Resultaten opgeslagen in: %s\n', results_dir);

%% ── 7. EO vs EC VERGELIJKING (OPTIONEEL) ─────────────────────────────────
load(fullfile(results_dir, 'PermEn_EO.mat'), 'PermEn_all', 'ch_labels'); PermEn_EO = PermEn_all;
load(fullfile(results_dir, 'PermEn_EC.mat'), 'PermEn_all'); PermEn_EC = PermEn_all;

mean_EO = mean(PermEn_EO, 1, 'omitnan');
mean_EC = mean(PermEn_EC, 1, 'omitnan');

figure('Name', 'EO vs EC – PermEn vergelijking', 'Color', 'w');
plot(mean_EO, 'b-o', 'DisplayName', 'Eyes Open');  hold on;
plot(mean_EC, 'r-o', 'DisplayName', 'Eyes Closed');
xticks(1:numel(ch_labels));
xticklabels(ch_labels);
xtickangle(45);
ylabel('Gemiddelde Permutation Entropy');
title('EO vs EC – Permutation Entropy per kanaal');
legend; grid on;
saveas(gcf, fullfile(results_dir, 'PermEn_EO_vs_EC.png'));