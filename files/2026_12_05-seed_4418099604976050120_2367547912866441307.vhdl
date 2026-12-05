-- Seed: 4418099604976050120,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity aq is
  port (bq : out real; pgomde : out std_logic; aqro : buffer time);
end aq;

architecture cm of aq is
  
begin
  -- Single-driven assignments
  aqro <= 3 sec;
  bq <= 16#5A.2#;
end cm;

entity ebrfv is
  port (vlhi : out real; zfu : out severity_level; jotyps : buffer real_vector(3 downto 1));
end ebrfv;

library ieee;
use ieee.std_logic_1164.all;

architecture ivvj of ebrfv is
  signal lgiqsydl : time;
  signal nlhitcf : std_logic;
begin
  czpt : entity work.aq
    port map (bq => vlhi, pgomde => nlhitcf, aqro => lgiqsydl);
  
  -- Single-driven assignments
  zfu <= FAILURE;
  
  -- Multi-driven assignments
  nlhitcf <= nlhitcf;
end ivvj;

library ieee;
use ieee.std_logic_1164.all;

entity yxgtjvol is
  port (qyqup : in integer; ziraooidx : linkage std_logic_vector(2 to 2));
end yxgtjvol;

library ieee;
use ieee.std_logic_1164.all;

architecture uqisranwch of yxgtjvol is
  signal wgcuhntuk : time;
  signal nhwtbyjvzq : real;
  signal oga : real_vector(3 downto 1);
  signal fpwvffrq : severity_level;
  signal khbq : real;
  signal ronlwwia : time;
  signal lnnlkf : std_logic;
  signal ufmwbwh : real;
begin
  fu : entity work.aq
    port map (bq => ufmwbwh, pgomde => lnnlkf, aqro => ronlwwia);
  xgpqhfxqs : entity work.ebrfv
    port map (vlhi => khbq, zfu => fpwvffrq, jotyps => oga);
  zl : entity work.aq
    port map (bq => nhwtbyjvzq, pgomde => lnnlkf, aqro => wgcuhntuk);
end uqisranwch;



-- Seed after: 373654822075547828,2367547912866441307
