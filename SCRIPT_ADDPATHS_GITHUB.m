% Voor het toevoegen van eeglab-pad en openen
addpath('Locatie EEGLAB Installatie')
eeglab

% Voor het toevoegen van fieldtrip pad (slaat niet op i.v.m. systeembeheer)
addpath('Locatie Fieldtrip Installatie')
ft_defaults
savepath

% Voor het testen van een pad maak gebruik van: which eeglab of which
% ft_specest_mtmfft