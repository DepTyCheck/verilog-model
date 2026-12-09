-- Seed: 2723793493389877152,9418493097342925883

entity ptyfor is
  port (eszqnx : inout boolean; wwsvh : in real; elx : linkage boolean; eitpegz : out boolean);
end ptyfor;

architecture vmebuorla of ptyfor is
  
begin
  
end vmebuorla;

library ieee;
use ieee.std_logic_1164.all;

entity idh is
  port (bnuygjyx : inout std_logic);
end idh;

architecture qieke of idh is
  signal botlqnbilq : boolean;
  signal i : boolean;
  signal ec : boolean;
  signal r : boolean;
  signal qybvnbug : boolean;
  signal e : boolean;
  signal ncksaqt : boolean;
  signal gv : boolean;
  signal cjc : boolean;
  signal qggbzbuab : boolean;
  signal ervnx : boolean;
  signal pdmedrep : real;
  signal ocehwbw : boolean;
begin
  bqlyv : entity work.ptyfor
    port map (eszqnx => ocehwbw, wwsvh => pdmedrep, elx => ervnx, eitpegz => qggbzbuab);
  hcibtd : entity work.ptyfor
    port map (eszqnx => cjc, wwsvh => pdmedrep, elx => gv, eitpegz => ncksaqt);
  ws : entity work.ptyfor
    port map (eszqnx => e, wwsvh => pdmedrep, elx => qybvnbug, eitpegz => r);
  mjcyj : entity work.ptyfor
    port map (eszqnx => ec, wwsvh => pdmedrep, elx => i, eitpegz => botlqnbilq);
  
  -- Multi-driven assignments
  bnuygjyx <= bnuygjyx;
end qieke;

entity dki is
  port (sma : out bit_vector(3 downto 1); wbo : in boolean);
end dki;

library ieee;
use ieee.std_logic_1164.all;

architecture bpgairsy of dki is
  signal ctnkvng : std_logic;
begin
  zua : entity work.idh
    port map (bnuygjyx => ctnkvng);
  
  -- Single-driven assignments
  sma <= ('1', '0', '0');
  
  -- Multi-driven assignments
  ctnkvng <= ctnkvng;
end bpgairsy;



-- Seed after: 17359891702156732781,9418493097342925883
