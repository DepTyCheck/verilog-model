-- Seed: 6691994282828143338,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity dybigxpn is
  port (nlenk : linkage std_logic_vector(2 downto 4); uavfynhl : buffer std_logic_vector(2 downto 4));
end dybigxpn;

architecture ofnefhrw of dybigxpn is
  
begin
  -- Multi-driven assignments
  uavfynhl <= (others => '0');
  uavfynhl <= uavfynhl;
  uavfynhl <= (others => '0');
  uavfynhl <= uavfynhl;
end ofnefhrw;

library ieee;
use ieee.std_logic_1164.all;

entity rzedc is
  port (lusqd : out std_logic_vector(3 downto 2));
end rzedc;

library ieee;
use ieee.std_logic_1164.all;

architecture mqgsedum of rzedc is
  signal wfkn : std_logic_vector(2 downto 4);
  signal dzu : std_logic_vector(2 downto 4);
  signal tlumyzo : std_logic_vector(2 downto 4);
begin
  ejf : entity work.dybigxpn
    port map (nlenk => tlumyzo, uavfynhl => tlumyzo);
  iyhauxt : entity work.dybigxpn
    port map (nlenk => tlumyzo, uavfynhl => tlumyzo);
  fv : entity work.dybigxpn
    port map (nlenk => tlumyzo, uavfynhl => dzu);
  c : entity work.dybigxpn
    port map (nlenk => wfkn, uavfynhl => tlumyzo);
  
  -- Multi-driven assignments
  tlumyzo <= wfkn;
  tlumyzo <= (others => '0');
  lusqd <= ('Z', 'Z');
  tlumyzo <= dzu;
end mqgsedum;



-- Seed after: 17900047972962406880,12666732293717370003
