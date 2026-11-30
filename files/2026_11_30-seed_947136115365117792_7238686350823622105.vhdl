-- Seed: 947136115365117792,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity ioilat is
  port (axtqrftn : inout time; zl : inout std_logic_vector(3 to 2));
end ioilat;

architecture nzfpeut of ioilat is
  
begin
  
end nzfpeut;

library ieee;
use ieee.std_logic_1164.all;

entity iwgqb is
  port (owxj : in std_logic_vector(4 to 1); zpyavfobm : out integer; nrbsgs : linkage std_logic; grszsj : out integer_vector(3 downto 3));
end iwgqb;

library ieee;
use ieee.std_logic_1164.all;

architecture tvpep of iwgqb is
  signal nmrpzffm : std_logic_vector(3 to 2);
  signal x : time;
  signal mwysjg : std_logic_vector(3 to 2);
  signal v : time;
begin
  fqhmxuaj : entity work.ioilat
    port map (axtqrftn => v, zl => mwysjg);
  oxdgvfn : entity work.ioilat
    port map (axtqrftn => x, zl => nmrpzffm);
  
  -- Single-driven assignments
  grszsj <= (others => 8#5#);
  
  -- Multi-driven assignments
  mwysjg <= nmrpzffm;
  nmrpzffm <= "";
  mwysjg <= mwysjg;
  nmrpzffm <= (others => '0');
end tvpep;

library ieee;
use ieee.std_logic_1164.all;

entity g is
  port (srpumm : buffer character; fwhnwugbl : out std_logic_vector(1 to 3); o : buffer integer);
end g;

library ieee;
use ieee.std_logic_1164.all;

architecture fu of g is
  signal ewqh : std_logic_vector(3 to 2);
  signal m : time;
begin
  r : entity work.ioilat
    port map (axtqrftn => m, zl => ewqh);
  
  -- Single-driven assignments
  o <= 2#1#;
  srpumm <= 'g';
  
  -- Multi-driven assignments
  fwhnwugbl <= fwhnwugbl;
  fwhnwugbl <= fwhnwugbl;
  fwhnwugbl <= fwhnwugbl;
end fu;



-- Seed after: 17513536115840952988,7238686350823622105
