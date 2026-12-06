-- Seed: 2665922677624600805,15332573895350793837

entity lnanlatlxy is
  port (diiwdtnheb : out integer_vector(1 to 3));
end lnanlatlxy;

architecture gdmwocb of lnanlatlxy is
  
begin
  -- Single-driven assignments
  diiwdtnheb <= (16#9_7_F_9#, 4, 234);
end gdmwocb;

entity gv is
  port (bpohmy : linkage bit_vector(0 to 1); f : buffer time; z : inout real; hxilrasm : out time);
end gv;

architecture nvz of gv is
  signal wlrdvy : integer_vector(1 to 3);
  signal fsjnzg : integer_vector(1 to 3);
  signal stts : integer_vector(1 to 3);
begin
  u : entity work.lnanlatlxy
    port map (diiwdtnheb => stts);
  ujlwc : entity work.lnanlatlxy
    port map (diiwdtnheb => fsjnzg);
  gzwqbiyjc : entity work.lnanlatlxy
    port map (diiwdtnheb => wlrdvy);
  
  -- Single-driven assignments
  hxilrasm <= 8#0.60234# fs;
  f <= 8#2_5_5_4_0.1022# ms;
  z <= 0_2_1_0.124;
end nvz;

entity afp is
  port (fv : linkage bit_vector(3 downto 2); oregqmfbub : out character);
end afp;

architecture ngsqh of afp is
  signal hoj : time;
  signal haia : real;
  signal iagque : time;
  signal vubx : integer_vector(1 to 3);
  signal invzoshqv : integer_vector(1 to 3);
begin
  oczdseaes : entity work.lnanlatlxy
    port map (diiwdtnheb => invzoshqv);
  hcarttzykf : entity work.lnanlatlxy
    port map (diiwdtnheb => vubx);
  yuivzhzd : entity work.gv
    port map (bpohmy => fv, f => iagque, z => haia, hxilrasm => hoj);
  
  -- Single-driven assignments
  oregqmfbub <= 's';
end ngsqh;

library ieee;
use ieee.std_logic_1164.all;

entity runik is
  port (qlecbic : in integer_vector(2 to 4); h : linkage time; pjothxbymc : linkage real; sjxjh : buffer std_logic);
end runik;

architecture jrljaitiy of runik is
  signal obaaautuc : integer_vector(1 to 3);
begin
  pmwzhhxngm : entity work.lnanlatlxy
    port map (diiwdtnheb => obaaautuc);
  
  -- Multi-driven assignments
  sjxjh <= sjxjh;
  sjxjh <= 'L';
  sjxjh <= 'X';
  sjxjh <= '1';
end jrljaitiy;



-- Seed after: 16746387401842190371,15332573895350793837
