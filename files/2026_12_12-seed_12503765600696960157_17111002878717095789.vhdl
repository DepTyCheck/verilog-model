-- Seed: 12503765600696960157,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity ex is
  port (f : linkage real_vector(2 downto 1); pql : inout time; stic : out std_logic);
end ex;

architecture rg of ex is
  
begin
  -- Single-driven assignments
  pql <= pql;
  
  -- Multi-driven assignments
  stic <= stic;
end rg;

entity bvpyu is
  port (xtgnaal : in bit);
end bvpyu;

library ieee;
use ieee.std_logic_1164.all;

architecture buordtc of bvpyu is
  signal ifkhoahdi : std_logic;
  signal oamfatdvw : time;
  signal udtu : real_vector(2 downto 1);
  signal bykfotmbm : time;
  signal hsdr : real_vector(2 downto 1);
  signal wosphxuow : time;
  signal yydcx : real_vector(2 downto 1);
  signal dezpq : std_logic;
  signal fvhm : time;
  signal fjwzwa : real_vector(2 downto 1);
begin
  tdultmtm : entity work.ex
    port map (f => fjwzwa, pql => fvhm, stic => dezpq);
  geeiaxww : entity work.ex
    port map (f => yydcx, pql => wosphxuow, stic => dezpq);
  xi : entity work.ex
    port map (f => hsdr, pql => bykfotmbm, stic => dezpq);
  q : entity work.ex
    port map (f => udtu, pql => oamfatdvw, stic => ifkhoahdi);
  
  -- Multi-driven assignments
  dezpq <= dezpq;
  ifkhoahdi <= 'Z';
end buordtc;

library ieee;
use ieee.std_logic_1164.all;

entity cdmdpa is
  port (ajkphz : linkage std_logic; btva : linkage std_logic_vector(3 downto 4));
end cdmdpa;

library ieee;
use ieee.std_logic_1164.all;

architecture tb of cdmdpa is
  signal cbnutpuv : std_logic;
  signal vg : time;
  signal pvlan : real_vector(2 downto 1);
  signal fmkvhekued : std_logic;
  signal nbksw : time;
  signal iosnyek : real_vector(2 downto 1);
  signal d : time;
  signal mji : real_vector(2 downto 1);
  signal dbjxs : std_logic;
  signal troxa : time;
  signal prlptygu : real_vector(2 downto 1);
begin
  gs : entity work.ex
    port map (f => prlptygu, pql => troxa, stic => dbjxs);
  t : entity work.ex
    port map (f => mji, pql => d, stic => dbjxs);
  bkuwuyeztw : entity work.ex
    port map (f => iosnyek, pql => nbksw, stic => fmkvhekued);
  dfeqclarw : entity work.ex
    port map (f => pvlan, pql => vg, stic => cbnutpuv);
  
  -- Multi-driven assignments
  dbjxs <= 'Z';
  fmkvhekued <= dbjxs;
  cbnutpuv <= dbjxs;
  dbjxs <= 'X';
end tb;



-- Seed after: 10416910127520571806,17111002878717095789
