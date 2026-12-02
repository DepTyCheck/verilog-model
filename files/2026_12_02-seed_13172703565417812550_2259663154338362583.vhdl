-- Seed: 13172703565417812550,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity lf is
  port (lhinkuqe : buffer severity_level; jbtsii : in time; llvnjay : in std_logic_vector(3 to 4));
end lf;

architecture rfqm of lf is
  
begin
  -- Single-driven assignments
  lhinkuqe <= lhinkuqe;
end rfqm;

entity rbyvineujh is
  port (mztuwyvjs : inout integer);
end rbyvineujh;

library ieee;
use ieee.std_logic_1164.all;

architecture ynqhpyklpg of rbyvineujh is
  signal fejlybnc : std_logic_vector(3 to 4);
  signal vshpf : time;
  signal maleofh : severity_level;
  signal mnypejyajf : severity_level;
  signal jjwi : std_logic_vector(3 to 4);
  signal z : time;
  signal rs : severity_level;
begin
  btnm : entity work.lf
    port map (lhinkuqe => rs, jbtsii => z, llvnjay => jjwi);
  mvvk : entity work.lf
    port map (lhinkuqe => mnypejyajf, jbtsii => z, llvnjay => jjwi);
  eulojgfzl : entity work.lf
    port map (lhinkuqe => maleofh, jbtsii => vshpf, llvnjay => fejlybnc);
  
  -- Single-driven assignments
  mztuwyvjs <= 3_3_3_1_1;
  
  -- Multi-driven assignments
  jjwi <= ('0', 'L');
end ynqhpyklpg;

library ieee;
use ieee.std_logic_1164.all;

entity cn is
  port (hvtei : buffer real; zcweqm : buffer std_logic_vector(3 to 2); gefzeuwu : out integer);
end cn;

library ieee;
use ieee.std_logic_1164.all;

architecture cwqeiwoazs of cn is
  signal etbsnb : std_logic_vector(3 to 4);
  signal gmvcicthv : time;
  signal eyyyf : severity_level;
begin
  ihpw : entity work.rbyvineujh
    port map (mztuwyvjs => gefzeuwu);
  kgiujfjak : entity work.lf
    port map (lhinkuqe => eyyyf, jbtsii => gmvcicthv, llvnjay => etbsnb);
  
  -- Multi-driven assignments
  zcweqm <= (others => '0');
end cwqeiwoazs;



-- Seed after: 16326306264366726905,2259663154338362583
