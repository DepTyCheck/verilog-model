-- Seed: 7342794567034289911,2259663154338362583

entity mnfsio is
  port (hpfra : buffer integer_vector(1 to 4); hw : inout bit);
end mnfsio;

architecture wo of mnfsio is
  
begin
  -- Single-driven assignments
  hw <= '1';
  hpfra <= hpfra;
end wo;

library ieee;
use ieee.std_logic_1164.all;

entity erxuaexg is
  port (bjwblrbf : out std_logic; xdoym : inout severity_level; yqbbani : inout integer; lx : out time);
end erxuaexg;

architecture fgq of erxuaexg is
  
begin
  -- Multi-driven assignments
  bjwblrbf <= 'U';
end fgq;

library ieee;
use ieee.std_logic_1164.all;

entity omreuluur is
  port (qewy : out time; ogdu : buffer time; emryrc : out severity_level; xo : inout std_logic_vector(0 downto 2));
end omreuluur;

architecture weo of omreuluur is
  signal f : bit;
  signal iszdrfho : integer_vector(1 to 4);
  signal o : bit;
  signal ageumdtpw : integer_vector(1 to 4);
  signal tszgugtix : bit;
  signal s : integer_vector(1 to 4);
begin
  gwrsxx : entity work.mnfsio
    port map (hpfra => s, hw => tszgugtix);
  ghzff : entity work.mnfsio
    port map (hpfra => ageumdtpw, hw => o);
  agkvvc : entity work.mnfsio
    port map (hpfra => iszdrfho, hw => f);
  
  -- Single-driven assignments
  emryrc <= emryrc;
  qewy <= 4 ps;
  ogdu <= qewy;
  
  -- Multi-driven assignments
  xo <= (others => '0');
  xo <= (others => '0');
end weo;

library ieee;
use ieee.std_logic_1164.all;

entity gncczzgyaa is
  port (kil : in std_logic_vector(0 downto 2); bmg : linkage std_logic);
end gncczzgyaa;

architecture a of gncczzgyaa is
  
begin
  
end a;



-- Seed after: 5616161425646116956,2259663154338362583
