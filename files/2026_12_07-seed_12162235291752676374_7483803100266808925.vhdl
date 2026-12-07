-- Seed: 12162235291752676374,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity urq is
  port (avsdhna : buffer std_logic_vector(2 to 4); q : buffer time; fdcor : linkage real; exsujow : linkage integer_vector(2 downto 3));
end urq;

architecture x of urq is
  
begin
  -- Single-driven assignments
  q <= q;
  
  -- Multi-driven assignments
  avsdhna <= ('U', 'X', 'W');
end x;

entity ps is
  port (bbzdtqwjf : out real; rko : inout real; zezhnocj : in real; yuuuzdb : in integer);
end ps;

library ieee;
use ieee.std_logic_1164.all;

architecture epnqi of ps is
  signal hz : integer_vector(2 downto 3);
  signal bxs : time;
  signal bj : integer_vector(2 downto 3);
  signal p : real;
  signal hbqvjkjlj : time;
  signal erlt : std_logic_vector(2 to 4);
begin
  xt : entity work.urq
    port map (avsdhna => erlt, q => hbqvjkjlj, fdcor => p, exsujow => bj);
  qgvgnnblq : entity work.urq
    port map (avsdhna => erlt, q => bxs, fdcor => rko, exsujow => hz);
  
  -- Multi-driven assignments
  erlt <= erlt;
end epnqi;

entity hhg is
  port (r : in integer; smjhhcg : out integer; ggceazsn : out time_vector(1 downto 2));
end hhg;

library ieee;
use ieee.std_logic_1164.all;

architecture gktmhwtvxc of hhg is
  signal ejuxh : integer_vector(2 downto 3);
  signal f : real;
  signal fm : time;
  signal qzxvpsjmd : integer_vector(2 downto 3);
  signal nzvzqeks : real;
  signal a : time;
  signal kmscgwv : std_logic_vector(2 to 4);
begin
  m : entity work.urq
    port map (avsdhna => kmscgwv, q => a, fdcor => nzvzqeks, exsujow => qzxvpsjmd);
  eaf : entity work.urq
    port map (avsdhna => kmscgwv, q => fm, fdcor => f, exsujow => ejuxh);
  
  -- Single-driven assignments
  smjhhcg <= smjhhcg;
  ggceazsn <= (others => 0 ns);
  
  -- Multi-driven assignments
  kmscgwv <= ('-', 'X', 'Z');
  kmscgwv <= ('W', '-', 'W');
  kmscgwv <= kmscgwv;
end gktmhwtvxc;



-- Seed after: 9125980034000732272,7483803100266808925
