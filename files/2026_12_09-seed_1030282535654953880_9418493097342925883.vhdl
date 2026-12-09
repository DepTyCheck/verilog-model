-- Seed: 1030282535654953880,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity nbyeci is
  port (txoncvqbaq : out std_logic; oevltovf : buffer std_logic; pjzcb : out std_logic_vector(1 downto 2); zwu : in character);
end nbyeci;

architecture ad of nbyeci is
  
begin
  
end ad;

entity etyzfcoa is
  port (yk : linkage integer_vector(3 to 3); hmyaubxgy : out real; d : in time);
end etyzfcoa;

library ieee;
use ieee.std_logic_1164.all;

architecture uprexnbt of etyzfcoa is
  signal hem : character;
  signal vpnt : std_logic_vector(1 downto 2);
  signal eofcbxotfg : std_logic;
  signal hfnimcofvi : character;
  signal uvzfcj : std_logic_vector(1 downto 2);
  signal lrbonsozvk : std_logic;
  signal ctfya : std_logic;
begin
  girjotq : entity work.nbyeci
    port map (txoncvqbaq => ctfya, oevltovf => lrbonsozvk, pjzcb => uvzfcj, zwu => hfnimcofvi);
  lpvfvbzy : entity work.nbyeci
    port map (txoncvqbaq => eofcbxotfg, oevltovf => ctfya, pjzcb => vpnt, zwu => hem);
  
  -- Single-driven assignments
  hmyaubxgy <= hmyaubxgy;
  hfnimcofvi <= hfnimcofvi;
  
  -- Multi-driven assignments
  eofcbxotfg <= ctfya;
  ctfya <= 'Z';
  ctfya <= eofcbxotfg;
end uprexnbt;

entity jthdddsqs is
  port (f : buffer boolean);
end jthdddsqs;

library ieee;
use ieee.std_logic_1164.all;

architecture vjzvmh of jthdddsqs is
  signal wvbyzksbtb : character;
  signal zoefi : std_logic_vector(1 downto 2);
  signal vpswvgj : std_logic;
  signal dqou : std_logic;
begin
  wzxrzmw : entity work.nbyeci
    port map (txoncvqbaq => dqou, oevltovf => vpswvgj, pjzcb => zoefi, zwu => wvbyzksbtb);
  qsddaxzib : entity work.nbyeci
    port map (txoncvqbaq => dqou, oevltovf => dqou, pjzcb => zoefi, zwu => wvbyzksbtb);
  
  -- Single-driven assignments
  f <= f;
end vjzvmh;



-- Seed after: 3262530497409405106,9418493097342925883
