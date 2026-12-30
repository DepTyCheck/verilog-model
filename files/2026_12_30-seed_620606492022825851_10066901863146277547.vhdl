-- Seed: 620606492022825851,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity pvmvv is
  port (cwfzphc : out std_logic_vector(0 downto 2); qaldbn : inout std_logic_vector(3 downto 1));
end pvmvv;

architecture fytqrux of pvmvv is
  
begin
  -- Multi-driven assignments
  cwfzphc <= "";
  qaldbn <= ('U', 'U', 'H');
end fytqrux;

library ieee;
use ieee.std_logic_1164.all;

entity cugvirzbyb is
  port (ferwhf : out real; bv : linkage std_logic_vector(2 to 4); jkfnbwxhuy : buffer real);
end cugvirzbyb;

architecture e of cugvirzbyb is
  
begin
  
end e;

library ieee;
use ieee.std_logic_1164.all;

entity asdrgmk is
  port (orfvqqnmay : in integer; ywyubg : inout std_logic_vector(3 to 0); rhfi : in std_logic_vector(1 to 4); fbus : linkage real);
end asdrgmk;

library ieee;
use ieee.std_logic_1164.all;

architecture gijnvqybs of asdrgmk is
  signal oayximj : std_logic_vector(3 downto 1);
  signal egyvjed : std_logic_vector(3 downto 1);
  signal ynwr : std_logic_vector(0 downto 2);
  signal vrmgwtwuug : std_logic_vector(3 downto 1);
  signal drkgr : real;
  signal gsaigbdhu : std_logic_vector(2 to 4);
  signal lvjowlos : real;
begin
  p : entity work.cugvirzbyb
    port map (ferwhf => lvjowlos, bv => gsaigbdhu, jkfnbwxhuy => drkgr);
  dbijct : entity work.pvmvv
    port map (cwfzphc => ywyubg, qaldbn => vrmgwtwuug);
  ajyiwadmcx : entity work.pvmvv
    port map (cwfzphc => ynwr, qaldbn => egyvjed);
  zekf : entity work.pvmvv
    port map (cwfzphc => ywyubg, qaldbn => oayximj);
end gijnvqybs;



-- Seed after: 15628540180154865021,10066901863146277547
