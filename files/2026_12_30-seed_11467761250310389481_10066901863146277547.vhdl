-- Seed: 11467761250310389481,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity sogodwlz is
  port (yxsvvaw : inout real; olwv : buffer time; a : linkage std_logic_vector(2 to 0));
end sogodwlz;

architecture uxdi of sogodwlz is
  
begin
  -- Single-driven assignments
  olwv <= 100.4_4_4_1_2 ns;
  yxsvvaw <= 1.4_3_2_1_1;
end uxdi;

library ieee;
use ieee.std_logic_1164.all;

entity czqamhtttc is
  port ( wwmvhlftdl : buffer integer_vector(0 to 3)
  ; bmneftbb : in std_logic_vector(4 downto 2)
  ; jpctrwn : out std_logic_vector(2 to 0)
  ; epgitrqvs : buffer real
  );
end czqamhtttc;

library ieee;
use ieee.std_logic_1164.all;

architecture u of czqamhtttc is
  signal uzdhhzs : std_logic_vector(2 to 0);
  signal riqjytmsga : time;
  signal vgvb : time;
  signal fk : real;
begin
  shkaqha : entity work.sogodwlz
    port map (yxsvvaw => fk, olwv => vgvb, a => jpctrwn);
  cfsmbwgszp : entity work.sogodwlz
    port map (yxsvvaw => epgitrqvs, olwv => riqjytmsga, a => uzdhhzs);
  
  -- Multi-driven assignments
  jpctrwn <= (others => '0');
end u;

library ieee;
use ieee.std_logic_1164.all;

entity loybinnfti is
  port (kohx : buffer std_logic; l : in real; djwlrnctt : in std_logic_vector(2 to 1); xzn : out time);
end loybinnfti;

library ieee;
use ieee.std_logic_1164.all;

architecture pouoyx of loybinnfti is
  signal j : std_logic_vector(2 to 0);
  signal vmap : time;
  signal gcpjl : real;
  signal q : real;
  signal hbqiigp : std_logic_vector(4 downto 2);
  signal jhh : integer_vector(0 to 3);
  signal rkmbq : std_logic_vector(2 to 0);
  signal gdonmh : real;
begin
  oixezsvf : entity work.sogodwlz
    port map (yxsvvaw => gdonmh, olwv => xzn, a => rkmbq);
  gnhq : entity work.czqamhtttc
    port map (wwmvhlftdl => jhh, bmneftbb => hbqiigp, jpctrwn => rkmbq, epgitrqvs => q);
  evslmmhk : entity work.sogodwlz
    port map (yxsvvaw => gcpjl, olwv => vmap, a => j);
  
  -- Multi-driven assignments
  rkmbq <= djwlrnctt;
  j <= djwlrnctt;
  hbqiigp <= ('W', 'Z', '1');
  kohx <= kohx;
end pouoyx;



-- Seed after: 9155471688348414705,10066901863146277547
