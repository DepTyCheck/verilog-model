-- Seed: 5066686735001121438,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity hulspxa is
  port (gvswwucq : in std_logic_vector(4 to 4); v : inout real; qxyil : out std_logic_vector(4 downto 1); uxptetc : buffer time);
end hulspxa;

architecture lskj of hulspxa is
  
begin
  -- Single-driven assignments
  uxptetc <= 2#0_1.1011# ms;
end lskj;

entity zqapuj is
  port (mfmjzat : linkage real_vector(4 downto 0));
end zqapuj;

library ieee;
use ieee.std_logic_1164.all;

architecture jd of zqapuj is
  signal ks : time;
  signal srnjyddly : std_logic_vector(4 downto 1);
  signal qyd : real;
  signal sumq : std_logic_vector(4 to 4);
begin
  zjrlkn : entity work.hulspxa
    port map (gvswwucq => sumq, v => qyd, qxyil => srnjyddly, uxptetc => ks);
  
  -- Multi-driven assignments
  sumq <= sumq;
  sumq <= sumq;
  sumq <= "X";
end jd;



-- Seed after: 16186203658562905617,14900487057628503029
