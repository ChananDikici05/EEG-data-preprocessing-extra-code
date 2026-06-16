%% SCRIPT_CHECK_MARKERS_RELAX.m
% Vergelijkt markers vóór en ná RELAX en exporteert naar Excel
%
% GEBRUIK:
%   Stap 1: Stel de paden in onderaan in de CONFIG sectie
%   Stap 2: Run het hele script in één keer
%          (het laadt automatisch beide bestanden en vergelijkt ze)
% =========================================================

%% CONFIG — pas deze paden aan
pad_voor  = 'Locatie Bestand met Markers voor RELAX';
bestand_voor = 'Naam Bestand met Markers voor RELAX';

pad_na    = 'Locatie Bestand na RELAX';
bestand_na   = 'Naam Bestand na RELAX';  % pas aan naar jouw RELAX output bestandsnaam

output_excel = 'Locatie van Excel Bestand Marker Vergelijking';

% =========================================================
%% STAP 1: Laad bestand vóór RELAX
fprintf('\n[1/4] Laden: %s\n', bestand_voor)
EEG_voor = pop_loadset(bestand_voor, pad_voor);
EEG_voor = eeg_checkset(EEG_voor);

marker_types_voor   = {EEG_voor.event.type}';
marker_latency_voor = ([EEG_voor.event.latency]' - 1) / EEG_voor.srate;

fprintf('      Markers gevonden vóór RELAX: %d\n', length(marker_types_voor))

%% STAP 2: Laad bestand ná RELAX
fprintf('\n[2/4] Laden: %s\n', bestand_na)
EEG_na = pop_loadset(bestand_na, pad_na);
EEG_na = eeg_checkset(EEG_na);

marker_types_na   = {EEG_na.event.type}';
marker_latency_na = ([EEG_na.event.latency]' - 1) / EEG_na.srate;

fprintf('      Markers gevonden ná RELAX: %d\n', length(marker_types_na))

%% STAP 3: Vergelijk markers op naam (niet op tijd, want RELAX verschuift tijden)
fprintf('\n[3/4] Markers vergelijken op naam...\n')

% Unieke markernamen vóór RELAX (exclusief boundary/RELAX events)
namen_voor = unique(marker_types_voor);
namen_na   = unique(marker_types_na);

% Filter RELAX-eigen markers uit de ná-lijst (boundary, RELAX events etc.)
% zodat we alleen jouw originele markers vergelijken
relax_eigen = {'boundary', 'RELAX', 'Bad', 'bad'};
is_relax_marker = false(length(namen_na), 1);
for r = 1:length(relax_eigen)
    is_relax_marker = is_relax_marker | contains(namen_na, relax_eigen{r});
end
namen_na_schoon = namen_na(~is_relax_marker);

% Bepaal welke namen verdwenen zijn
verwijderd_namen = setdiff(namen_voor, namen_na_schoon);
bewaard_namen    = intersect(namen_voor, namen_na_schoon);

% Bouw tabel van bewaarde markers (naam + tijd uit ná-bestand)
bewaard_types   = {};
bewaard_tijden  = [];
for i = 1:length(marker_types_na)
    if ismember(marker_types_na{i}, bewaard_namen)
        bewaard_types{end+1,1}  = marker_types_na{i};
        bewaard_tijden(end+1,1) = marker_latency_na(i);
    end
end

%% STAP 4: Exporteer naar Excel
fprintf('\n[4/4] Exporteren naar Excel...\n')

% Tabblad 1: bewaarde markers met naam en tijd
tabel_bewaard = table(bewaard_types, bewaard_tijden, ...
    'VariableNames', {'Marker', 'Tijd_sec_na_RELAX'});
tabel_bewaard = sortrows(tabel_bewaard, 'Tijd_sec_na_RELAX');

% Tabblad 2: verwijderde markernamen
if ~isempty(verwijderd_namen)
    tabel_verwijderd = table(verwijderd_namen, ...
        'VariableNames', {'Verwijderde_marker_naam'});
else
    tabel_verwijderd = table({'Geen markers verwijderd'}, ...
        'VariableNames', {'Verwijderde_marker_naam'});
end

% Tabblad 3: alle markers vóór RELAX met naam en tijd
tabel_voor = table(marker_types_voor, marker_latency_voor, ...
    'VariableNames', {'Marker', 'Tijd_sec_voor_RELAX'});
tabel_voor = sortrows(tabel_voor, 'Tijd_sec_voor_RELAX');

writetable(tabel_voor,       output_excel, 'Sheet', 'Alle_markers_voor_RELAX')
writetable(tabel_bewaard,    output_excel, 'Sheet', 'Bewaard_na_RELAX')
writetable(tabel_verwijderd, output_excel, 'Sheet', 'Verwijderd_door_RELAX')

%% Samenvatting
fprintf('\n========== SAMENVATTING ==========\n')
fprintf('Totaal markers vóór RELAX : %d\n', length(marker_types_voor))
fprintf('Totaal markers ná RELAX   : %d\n', length(marker_types_na))
fprintf('Unieke markernamen vóór   : %d\n', length(namen_voor))
fprintf('Bewaard (op naam)         : %d\n', length(bewaard_namen))
fprintf('Verwijderd (op naam)      : %d\n', length(verwijderd_namen))
fprintf('Excel opgeslagen als      : %s\n', output_excel)
fprintf('  Tabblad 1: Alle_markers_voor_RELAX\n')
fprintf('  Tabblad 2: Bewaard_na_RELAX\n')
fprintf('  Tabblad 3: Verwijderd_door_RELAX\n')
fprintf('==================================\n\n')

if ~isempty(verwijderd_namen)
    fprintf('Verwijderde markernamen:\n')
    for i = 1:length(verwijderd_namen)
        fprintf('  - %s\n', verwijderd_namen{i})
    end
else
    fprintf('Alle markernamen zijn bewaard na RELAX!\n')
end