-- Seed: 13216086545242254330,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity hwd is
  port (p : in std_logic_vector(3 to 1));
end hwd;

architecture ldtyhv of hwd is
  
begin
  
end ldtyhv;

library ieee;
use ieee.std_logic_1164.all;

entity zwcwlwsvug is
  port (xsv : linkage std_logic);
end zwcwlwsvug;

library ieee;
use ieee.std_logic_1164.all;

architecture lt of zwcwlwsvug is
  signal pcot : std_logic_vector(3 to 1);
  signal jnobqd : std_logic_vector(3 to 1);
  signal wyp : std_logic_vector(3 to 1);
begin
  hnhtgqlh : entity work.hwd
    port map (p => wyp);
  qvye : entity work.hwd
    port map (p => jnobqd);
  pamdjdt : entity work.hwd
    port map (p => pcot);
  
  -- Multi-driven assignments
  jnobqd <= wyp;
  wyp <= pcot;
end lt;

library ieee;
use ieee.std_logic_1164.all;

entity uuvnnnbd is
  port (fupjbr : buffer std_logic; gdcx : in std_logic_vector(1 to 0); jrcd : linkage integer);
end uuvnnnbd;

library ieee;
use ieee.std_logic_1164.all;

architecture ogqjlljk of uuvnnnbd is
  signal d : std_logic_vector(3 to 1);
begin
  dlkv : entity work.hwd
    port map (p => gdcx);
  kdmcgw : entity work.hwd
    port map (p => d);
  
  -- Multi-driven assignments
  d <= (others => '0');
  fupjbr <= fupjbr;
  fupjbr <= fupjbr;
  fupjbr <= fupjbr;
end ogqjlljk;



-- Seed after: 13730549806838282837,17111002878717095789
