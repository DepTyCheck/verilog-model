-- Seed: 4068649311614309838,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity igemrbck is
  port (smavq : in integer; smkemimz : inout std_logic_vector(2 downto 4); ae : buffer integer);
end igemrbck;

architecture pba of igemrbck is
  
begin
  -- Single-driven assignments
  ae <= smavq;
  
  -- Multi-driven assignments
  smkemimz <= (others => '0');
  smkemimz <= smkemimz;
  smkemimz <= (others => '0');
end pba;

library ieee;
use ieee.std_logic_1164.all;

entity xnno is
  port (gqs : linkage boolean_vector(3 downto 0); plshmyxl : in std_logic; mqhoep : out bit);
end xnno;

architecture epsulf of xnno is
  
begin
  -- Single-driven assignments
  mqhoep <= mqhoep;
end epsulf;



-- Seed after: 8067330692272953081,4264563900916752515
