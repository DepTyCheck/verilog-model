-- Seed: 14435340629780420048,2259663154338362583

entity pt is
  port (xvhndjumo : in boolean_vector(1 to 0));
end pt;

architecture upmzbbgbu of pt is
  
begin
  
end upmzbbgbu;

library ieee;
use ieee.std_logic_1164.all;

entity irj is
  port (jnjookq : linkage std_logic_vector(4 downto 2));
end irj;

architecture hxhsrufony of irj is
  signal ngmoab : boolean_vector(1 to 0);
  signal lwhlkyhkk : boolean_vector(1 to 0);
  signal oe : boolean_vector(1 to 0);
begin
  qjv : entity work.pt
    port map (xvhndjumo => oe);
  jsn : entity work.pt
    port map (xvhndjumo => lwhlkyhkk);
  sganywlbi : entity work.pt
    port map (xvhndjumo => ngmoab);
  
  -- Single-driven assignments
  oe <= ngmoab;
  ngmoab <= (others => TRUE);
end hxhsrufony;

library ieee;
use ieee.std_logic_1164.all;

entity hpfiju is
  port (rzkwy : in time; q : out std_logic; ok : out integer);
end hpfiju;

architecture xpppsmybt of hpfiju is
  
begin
  -- Single-driven assignments
  ok <= ok;
  
  -- Multi-driven assignments
  q <= 'L';
  q <= 'L';
  q <= 'U';
  q <= '1';
end xpppsmybt;

entity lb is
  port (ssyy : in string(3 downto 4); nyzlhcrjc : out time; uabkpclwm : buffer time; lcemx : buffer time);
end lb;

library ieee;
use ieee.std_logic_1164.all;

architecture tb of lb is
  signal kenp : std_logic_vector(4 downto 2);
  signal mlmkspbmo : boolean_vector(1 to 0);
begin
  zjrhkfpcs : entity work.pt
    port map (xvhndjumo => mlmkspbmo);
  i : entity work.irj
    port map (jnjookq => kenp);
  
  -- Single-driven assignments
  lcemx <= nyzlhcrjc;
  
  -- Multi-driven assignments
  kenp <= "LZW";
  kenp <= kenp;
  kenp <= ('0', '1', 'L');
end tb;



-- Seed after: 3655323605991726567,2259663154338362583
