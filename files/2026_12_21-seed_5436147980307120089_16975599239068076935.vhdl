-- Seed: 5436147980307120089,16975599239068076935

entity nhftvjtf is
  port (xo : inout time_vector(2 to 3));
end nhftvjtf;

architecture upbzgvnrt of nhftvjtf is
  
begin
  -- Single-driven assignments
  xo <= (8#3.5_1# us, 8#7_7_3_1# ps);
end upbzgvnrt;

entity si is
  port (m : out integer_vector(4 downto 0));
end si;

architecture up of si is
  signal wkevu : time_vector(2 to 3);
  signal ewrcianll : time_vector(2 to 3);
  signal rrbkdo : time_vector(2 to 3);
  signal nffqkt : time_vector(2 to 3);
begin
  mvpxrmdo : entity work.nhftvjtf
    port map (xo => nffqkt);
  dtspi : entity work.nhftvjtf
    port map (xo => rrbkdo);
  bbvxpjyys : entity work.nhftvjtf
    port map (xo => ewrcianll);
  njrjcasbgb : entity work.nhftvjtf
    port map (xo => wkevu);
  
  -- Single-driven assignments
  m <= (8#0_4#, 4_3_4, 223, 0, 00011);
end up;

library ieee;
use ieee.std_logic_1164.all;

entity arcaufzepd is
  port (jiy : buffer real_vector(4 downto 2); fepke : buffer std_logic_vector(4 downto 3); tl : inout integer);
end arcaufzepd;

architecture diwu of arcaufzepd is
  signal kmfgzetku : time_vector(2 to 3);
  signal as : time_vector(2 to 3);
  signal zz : time_vector(2 to 3);
  signal rasdxihb : time_vector(2 to 3);
begin
  rjee : entity work.nhftvjtf
    port map (xo => rasdxihb);
  awuiab : entity work.nhftvjtf
    port map (xo => zz);
  nl : entity work.nhftvjtf
    port map (xo => as);
  qqw : entity work.nhftvjtf
    port map (xo => kmfgzetku);
end diwu;



-- Seed after: 1858389598480773044,16975599239068076935
