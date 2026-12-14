-- Seed: 17211718413330141862,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity uocsjp is
  port (erzgbc : in std_logic_vector(1 to 4); pn : in string(3 downto 3));
end uocsjp;

architecture xpzouef of uocsjp is
  
begin
  
end xpzouef;

library ieee;
use ieee.std_logic_1164.all;

entity wawwpj is
  port (lto : in time_vector(2 downto 4); mjdwrb : linkage std_logic; vsmwifs : inout time; hykhbetf : inout std_logic_vector(0 to 0));
end wawwpj;

library ieee;
use ieee.std_logic_1164.all;

architecture tbbnx of wawwpj is
  signal mwvaegzzve : string(3 downto 3);
  signal eibjbysuq : std_logic_vector(1 to 4);
begin
  mivnabsl : entity work.uocsjp
    port map (erzgbc => eibjbysuq, pn => mwvaegzzve);
  
  -- Single-driven assignments
  mwvaegzzve <= (others => 'c');
  vsmwifs <= 8#17.1# us;
  
  -- Multi-driven assignments
  hykhbetf <= hykhbetf;
  hykhbetf <= hykhbetf;
  eibjbysuq <= eibjbysuq;
  hykhbetf <= (others => '1');
end tbbnx;

entity uzkj is
  port (fjxpxs : in time_vector(3 to 2));
end uzkj;

library ieee;
use ieee.std_logic_1164.all;

architecture plat of uzkj is
  signal knisqlq : time;
  signal nz : std_logic;
  signal qyba : time_vector(2 downto 4);
  signal y : std_logic_vector(0 to 0);
  signal yzgownxnxb : time;
  signal tcq : std_logic;
begin
  hlrepq : entity work.wawwpj
    port map (lto => fjxpxs, mjdwrb => tcq, vsmwifs => yzgownxnxb, hykhbetf => y);
  xmu : entity work.wawwpj
    port map (lto => qyba, mjdwrb => nz, vsmwifs => knisqlq, hykhbetf => y);
  
  -- Single-driven assignments
  qyba <= (others => 0 ns);
  
  -- Multi-driven assignments
  nz <= 'U';
  tcq <= tcq;
  tcq <= '0';
  nz <= tcq;
end plat;



-- Seed after: 1302008719660627922,6550258720498920545
