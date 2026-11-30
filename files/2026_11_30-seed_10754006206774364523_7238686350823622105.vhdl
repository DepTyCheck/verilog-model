-- Seed: 10754006206774364523,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity sidlqn is
  port (jzxp : linkage real; h : inout time; ymvy : buffer std_logic_vector(2 downto 0));
end sidlqn;

architecture yafjph of sidlqn is
  
begin
  -- Single-driven assignments
  h <= 2#1_0_0.0# fs;
  
  -- Multi-driven assignments
  ymvy <= ymvy;
  ymvy <= "ZU-";
  ymvy <= "H1X";
end yafjph;

library ieee;
use ieee.std_logic_1164.all;

entity ieajmav is
  port (qnuzgkbt : inout time; tyiuvrrbv : out integer; ykkvqmt : out std_logic; ryawd : inout real_vector(2 to 2));
end ieajmav;

library ieee;
use ieee.std_logic_1164.all;

architecture uo of ieajmav is
  signal uqeomwbloz : real;
  signal gytp : std_logic_vector(2 downto 0);
  signal fuhz : time;
  signal kpuianu : real;
  signal hnn : std_logic_vector(2 downto 0);
  signal i : time;
  signal cf : real;
begin
  l : entity work.sidlqn
    port map (jzxp => cf, h => i, ymvy => hnn);
  u : entity work.sidlqn
    port map (jzxp => kpuianu, h => fuhz, ymvy => gytp);
  zxknc : entity work.sidlqn
    port map (jzxp => uqeomwbloz, h => qnuzgkbt, ymvy => hnn);
  
  -- Single-driven assignments
  tyiuvrrbv <= tyiuvrrbv;
  ryawd <= ryawd;
  
  -- Multi-driven assignments
  ykkvqmt <= ykkvqmt;
  ykkvqmt <= 'X';
  gytp <= hnn;
end uo;



-- Seed after: 10634715402710648730,7238686350823622105
