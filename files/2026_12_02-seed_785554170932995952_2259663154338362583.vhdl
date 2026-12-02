-- Seed: 785554170932995952,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity f is
  port (clicofdi : inout time; j : inout std_logic_vector(0 to 3));
end f;

architecture nty of f is
  
begin
  -- Single-driven assignments
  clicofdi <= 12341 ps;
  
  -- Multi-driven assignments
  j <= j;
  j <= ('0', '1', 'Z', 'L');
  j <= j;
end nty;

entity nw is
  port (jv : buffer time; pzuylm : out severity_level);
end nw;

library ieee;
use ieee.std_logic_1164.all;

architecture xecrhwru of nw is
  signal uxvtixgvh : std_logic_vector(0 to 3);
begin
  qccq : entity work.f
    port map (clicofdi => jv, j => uxvtixgvh);
  
  -- Single-driven assignments
  pzuylm <= pzuylm;
  
  -- Multi-driven assignments
  uxvtixgvh <= ('Z', 'H', 'L', '0');
end xecrhwru;

entity muijhqallq is
  port (adurxz : inout real_vector(0 to 1); lt : buffer boolean_vector(1 to 0));
end muijhqallq;

library ieee;
use ieee.std_logic_1164.all;

architecture frbkkakts of muijhqallq is
  signal q : severity_level;
  signal wmd : time;
  signal xrgdximtph : severity_level;
  signal hbknfkc : time;
  signal y : std_logic_vector(0 to 3);
  signal ncwq : time;
begin
  mubq : entity work.f
    port map (clicofdi => ncwq, j => y);
  fqxqe : entity work.nw
    port map (jv => hbknfkc, pzuylm => xrgdximtph);
  ighxaa : entity work.nw
    port map (jv => wmd, pzuylm => q);
  
  -- Single-driven assignments
  lt <= (others => TRUE);
  adurxz <= (4_1.3_0_2_3_2, 16#B.B_4_C_5_8#);
  
  -- Multi-driven assignments
  y <= "1WL1";
end frbkkakts;



-- Seed after: 13354613958761546688,2259663154338362583
