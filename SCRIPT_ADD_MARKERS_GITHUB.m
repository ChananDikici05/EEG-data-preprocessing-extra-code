%% MARKERS TOEVOEGEN AAN EEG DATA
% Dit script voegt elke 2 seconden een marker toe aan je EEG data
% met de juiste namen voor Eyes Open (EO) en Eyes Closed (EC) blokken

% -------------------------------------------------------------------------
% Stap 1: Laad de EEG data
% -------------------------------------------------------------------------
EEG = pop_biosig('Locatie Ruwe Data (bdf)');
EEG = eeg_checkset(EEG);

%om de niet-eeg kanalen eruit te halen (anders runt RELAX niet)
 EEG = pop_select(EEG, 'nochannel', {'ExG 1','ExG 2','ACC22','ACC23','ACC24','Packet Counter'});

% -------------------------------------------------------------------------
% Stap 2: Definieer de blokken
% -------------------------------------------------------------------------
srate    = EEG.srate;   % Samplerate automatisch uit data halen
interval = 2;           % Marker elke 2 seconden

% Zoek de beginmarker op (type = 1)
begin_idx = find([EEG.event.type] == 1);
begin_latency = EEG.event(begin_idx).latency;   % in samples
begin_sec     = (begin_latency - 1) / srate;    % naar seconden
disp(['Beginmarker gevonden op: ', num2str(begin_sec), ' sec'])

% Blokken relatief aan beginmarker (in seconden)
EO_blocks = [begin_sec,       begin_sec + 120;
             begin_sec + 240, begin_sec + 360];

EC_blocks = [begin_sec + 120, begin_sec + 240;
             begin_sec + 360, begin_sec + 480]; % 2 sec eerder stoppen

% -------------------------------------------------------------------------
% Stap 3: Maak lege new_events met dezelfde velden als EEG.event
% -------------------------------------------------------------------------
template   = EEG.event(1);   % kopieer veldstructuur
fn         = fieldnames(template);

% Maak lege structuur met exact dezelfde velden
new_events = struct();
for f = 1:length(fn)
    new_events(1).(fn{f}) = [];
end
new_events = new_events([]); % maak leeg

EO_counter = 1;
EC_counter = 1;

% -------------------------------------------------------------------------
% Eyes Open markers
% -------------------------------------------------------------------------
for b = 1:size(EO_blocks, 1)
    t_start = EO_blocks(b, 1);
    t_end   = EO_blocks(b, 2);

    for t = t_start:interval:t_end-interval
        new_event = template;
        new_event.type     = sprintf('EO_%d', EO_counter);
        new_event.latency  = t * srate + 1;

        if isempty(new_events)
            new_events = new_event;
        else
            new_events(end+1) = new_event;
        end

        EO_counter = EO_counter + 1;
    end
end

% -------------------------------------------------------------------------
% Eyes Closed markers
% -------------------------------------------------------------------------
for b = 1:size(EC_blocks, 1)
    t_start = EC_blocks(b, 1);
    t_end   = EC_blocks(b, 2);

    for t = t_start:interval:t_end
        new_event = template;
        new_event.type     = sprintf('EC_%d', EC_counter);
        new_event.latency  = t * srate + 1;

        new_events(end+1) = new_event;

        EC_counter = EC_counter + 1;
    end
end

% -------------------------------------------------------------------------
% Stap 4: Samenvoegen, sorteren en checken
% -------------------------------------------------------------------------
EEG.event = [EEG.event, new_events];

[~, sort_idx] = sort([EEG.event.latency]);
EEG.event = EEG.event(sort_idx);

EEG = eeg_checkset(EEG, 'eventconsistency');

% -------------------------------------------------------------------------
% Stap 5: Controleer resultaat
% -------------------------------------------------------------------------
disp(['Totaal aantal markers: ', num2str(length(EEG.event))])

for i = 1:min(10, length(EEG.event))
    fprintf('Marker %d: type = %s, tijd = %.2f sec\n', ...
        i, EEG.event(i).type, (EEG.event(i).latency - 1) / srate)
end

% -------------------------------------------------------------------------
% -------------------------------------------------------------------------
% Stap 6: Verwijder originele markers (type 1 en 2)
% -------------------------------------------------------------------------
verwijder_idx = find(strcmp({EEG.event.type}, '1') | strcmp({EEG.event.type}, '2'));
EEG.event(verwijder_idx) = [];
EEG = eeg_checkset(EEG, 'eventconsistency');
fprintf('Originele markers verwijderd. Markers over: %d\n', length(EEG.event))

% -------------------------------------------------------------------------
% Stap 7: Opslaan als .set
% -------------------------------------------------------------------------
EEG = pop_saveset(EEG, 'filename', 'Naam Nieuw Document (set)', ...
    'filepath', 'Locatie Opslaan Nieuw Document');
disp('Opgeslagen!')

% To check marker time:
%  for i = insert lower limit : insert upper limit
%   fprintf('Marker %d: type = %s, tijd = %.2f sec\n' , ...
%    i, EEG.event(i).type, (EEG.event(i).latency - 1) / srate)

% Alle markers overzichtelijk weergeven
% for i = 1:length(EEG.event)
%    fprintf('Marker %d: type = %s, tijd = %.2f sec\n', ...
%        i, num2str(EEG.event(i).type), (EEG.event(i).latency - 1) / EEG.srate)
% end