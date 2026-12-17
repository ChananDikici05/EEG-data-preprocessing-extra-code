%% Resting State EEG – Sample Entropy per kanaal (EO & EC)
%
%  Vereisten:
%    - EntropyHub toolbox  (MATLAB Add-On Explorer of File Exchange)
%    - EEGLAB              (voor pop_loadset)
%
%  Verwachte mapstructuur:
%    base_dir/
%      Eyes open data Entropy/Epoched/    → sub01_EO.set + .fdt, sub02_EO.set ...
%      Eyes closed data Entropy/Epoched/  → sub01_EC.set + .fdt, sub02_EC.set ...
%
%  Output:
%    results_dir/SampEn_EO.mat  |  SampEn_EC.mat
%    results_dir/SampEn_EO.csv  |  SampEn_EC.csv
%      → rijen = subjects, kolommen = kanalen
%
%  Parameters (Costa et al., 2002 – standaard voor EEG):
%    m = 2,  r = 0.2 × SD(epoch),  tau = 1

clear; clc;

%% ── 1. PADEN INSTELLEN ───────────────────────────────────────────────────
base_dir    = 'O:\Groep Geuze\25U-0000_MECS\F_DataAnalysis\1g_Testomgeving\Chanan\Sorted_and_Marked_Data\Sorted extra\RELAXProcessed\Cleaned_Data\Blocked extra\Split\FIL EN EX';

data_dir_EO = fullfile(base_dir, 'EO FIL EN EX');     % map met EO .set bestanden
data_dir_EC = fullfile(base_dir, 'Ec FIL EN EX');   % map met EC .set bestanden

results_dir = fullfile(base_dir, 'Pad om de uitkomstmaten op te slaan');   % map voor resultaten
eeglab_path = 'Pad naar eeglab';      % pad naar EEGLAB hoofdmap

% Voeg EEGLAB toe aan pad als dat nog niet gedaan is
if ~exist('pop_loadset', 'file')
    addpath(genpath(eeglab_path));
    eeglab nogui;
end
%% ── 2. PARAMETERS ────────────────────────────────────────────────────────
m        = 2;     % embedding dimensie
tau      = 1;     % tijdsvertraging (samples)
r_factor = 0.2;   % tolerantie als fractie van SD (per epoch)

%% ── 3. BESTANDEN ZOEKEN ──────────────────────────────────────────────────
files_EO = dir(fullfile(data_dir_EO, '*.set'));
files_EC = dir(fullfile(data_dir_EC, '*.set'));

fprintf('Gevonden: %d EO-bestanden, %d EC-bestanden\n', ...
    numel(files_EO), numel(files_EC));

if isempty(files_EO) || isempty(files_EC)
    error('Geen .set bestanden gevonden. Controleer data_dir_EO en data_dir_EC.');
end

%% ── 4. HOOFDFUNCTIE: SAMPEN BEREKENEN ───────────────────────────────────
condities = {'EO', 'EC'};
files_per_conditie = {files_EO, files_EC};
datadir_per_conditie = {data_dir_EO, data_dir_EC};

for c = 1:2
    conditie = condities{c};
    files    = files_per_conditie{c};
    cur_data_dir = datadir_per_conditie{c};
    n_subs   = numel(files);

    fprintf('\n===== Conditie: %s (%d subjects) =====\n', conditie, n_subs);

    SampEn_all  = [];
    subject_ids = {};

    for s = 1:n_subs
        fname = files(s).name;
        fpath = fullfile(cur_data_dir, fname);

        sub_id = regexp(fname, 'MECS_\d+', 'match', 'once');
        subject_ids{s} = sub_id;

        fprintf('  [%d/%d] %s ... ', s, n_subs, sub_id);

        try
            EEG = pop_loadset('filename', fname, 'filepath', cur_data_dir);
        catch ME
            warning('Laden mislukt voor %s: %s', fname, ME.message);
            continue
        end

        n_kanalen = EEG.nbchan;
        n_epochs  = EEG.trials;

        if n_epochs < 1
            warning('Geen epochs gevonden in %s, overgeslagen.', fname);
            continue
        end

        SampEn_sub = NaN(n_kanalen, n_epochs);

        for ch = 1:n_kanalen
            for ep = 1:n_epochs
                sig = squeeze(EEG.data(ch, :, ep))';
                r   = r_factor * std(sig);

                if r == 0
                    continue
                end

                try
                    Samp = SampEn(sig, 'm', m, 'tau', tau, 'r', r);
                    SampEn_sub(ch, ep) = Samp(end);
                catch
                end
            end
        end

        SampEn_mean_sub = mean(SampEn_sub, 2, 'omitnan')';

        if isempty(SampEn_all)
            SampEn_all = NaN(n_subs, n_kanalen);
        end
        SampEn_all(s, :) = SampEn_mean_sub;

        fprintf('klaar (%d epochs, %d kanalen)\n', n_epochs, n_kanalen);
    end

    %% Check of er überhaupt iets is geladen
    if isempty(SampEn_all) || ~exist('EEG', 'var')
        warning('Geen (geldige) bestanden geladen voor conditie %s, sla deze conditie over.', conditie);
        continue
    end

    %% Kanaallabels ophalen van laatste geladen EEG
    ch_labels = {EEG.chanlocs.labels};

    %% Gemiddelde entropie per subject (over alle kanalen)
SampEn_per_subject = mean(SampEn_all, 2, 'omitnan');  % 1 waarde per subject

%% Gemiddelde entropie frontale kanalen per subject
frontale_kanalen = {'F7', 'Fp1', 'Fp2', 'F8', 'F3', 'Fz', 'F4'};
frontaal_idx = find(ismember(ch_labels, frontale_kanalen));

if isempty(frontaal_idx)
    warning('Geen frontale kanalen gevonden in ch_labels, frontale gemiddelde overgeslagen.');
    SampEn_frontaal = NaN(n_subs, 1);
else
    SampEn_frontaal = mean(SampEn_all(:, frontaal_idx), 2, 'omitnan');
end

    %% ── 5. OPSLAAN ───────────────────────────────────────────────────────
    if ~exist(results_dir, 'dir')
        mkdir(results_dir);
    end

    % .mat opslaan
    mat_file = fullfile(results_dir, sprintf('SampEn_%s.mat', conditie));
    save(mat_file, 'SampEn_all', 'SampEn_per_subject', 'SampEn_frontaal', 'subject_ids', 'ch_labels', ...
    'm', 'tau', 'r_factor', 'conditie');
    fprintf('\nOpgeslagen: %s\n', mat_file);

    % .csv opslaan (rijen = subjects, kolommen = kanalen)
    csv_file = fullfile(results_dir, sprintf('SampEn_%s.csv', conditie));
    T = array2table(SampEn_all, ...
        'RowNames',    subject_ids, ...
        'VariableNames', ch_labels);
xlsx_file = fullfile(results_dir, sprintf('SampEn_%s.xlsx', conditie));
writetable(T, xlsx_file, 'WriteRowNames', true);
T_subjectMean = table(subject_ids', SampEn_per_subject, SampEn_frontaal, ...
    'VariableNames', {'Subject', 'SampEn_mean', 'SampEn_frontaal_mean'});
writetable(T_subjectMean, fullfile(results_dir, sprintf('SampEn_%s_per_subject.xlsx', conditie)));
    fprintf('Opgeslagen: %s\n', csv_file);

    %% ── 6. SNELLE VISUALISATIE ───────────────────────────────────────────
    figure('Name', sprintf('SampEn – %s', conditie), 'Color', 'w');

    % Gemiddelde SampEn per kanaal over alle subjects
    mean_per_ch = mean(SampEn_all, 1, 'omitnan');
    sem_per_ch  = std(SampEn_all, 0, 1, 'omitnan') / sqrt(n_subs);

    subplot(2,1,1);
    bar(mean_per_ch, 'FaceColor', [0.2 0.5 0.8]);
    hold on;
    errorbar(1:n_kanalen, mean_per_ch, sem_per_ch, 'k.', 'LineWidth', 1);
    xticks(1:n_kanalen);
    xticklabels(ch_labels);
    xtickangle(45);
    ylabel('Sample Entropy (gem ± SEM)');
    title(sprintf('Resting State EEG – SampEn per kanaal [%s]', conditie));
    grid on;

    % Histogram van alle waarden
    subplot(2,1,2);
    histogram(SampEn_all(:), 20, 'FaceColor', [0.2 0.5 0.8], 'EdgeColor', 'w');
    xlabel('Sample Entropy');
    ylabel('Frequentie');
    title(sprintf('Verdeling SampEn over subjects & kanalen [%s]', conditie));
    grid on;

    saveas(gcf, fullfile(results_dir, sprintf('SampEn_%s_plot.png', conditie)));
end

fprintf('\n✓ Klaar! Resultaten opgeslagen in: %s\n', results_dir);

%% ── 7. EO vs EC VERGELIJKING (OPTIONEEL) ─────────────────────────────────
% Laad beide resultaten en vergelijk gemiddelde SampEn per kanaal
load(fullfile(results_dir, 'SampEn_EO.mat'), 'SampEn_all'); SampEn_EO = SampEn_all;
load(fullfile(results_dir, 'SampEn_EC.mat'), 'SampEn_all'); SampEn_EC = SampEn_all;

mean_EO = mean(SampEn_EO, 1, 'omitnan');
mean_EC = mean(SampEn_EC, 1, 'omitnan');

figure('Name', 'EO vs EC – SampEn vergelijking', 'Color', 'w');
plot(mean_EO, 'b-o', 'DisplayName', 'Eyes Open');  hold on;
plot(mean_EC, 'r-o', 'DisplayName', 'Eyes Closed');
xticks(1:n_kanalen);
xticklabels(ch_labels);
xtickangle(45);
ylabel('Gemiddelde Sample Entropy');
title('EO vs EC – Sample Entropy per kanaal');
legend; grid on;
saveas(gcf, fullfile(results_dir, 'SampEn_EO_vs_EC.png'));