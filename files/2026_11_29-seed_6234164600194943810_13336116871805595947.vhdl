-- Seed: 6234164600194943810,13336116871805595947

entity slwamm is
  port (cwhgadcy : inout real; fqd : out bit; ixhazfq : inout real);
end slwamm;

architecture x of slwamm is
  
begin
  -- Single-driven assignments
  cwhgadcy <= ixhazfq;
  fqd <= '1';
  ixhazfq <= cwhgadcy;
end x;

entity vpzyyphep is
  port (djedqkf : buffer boolean_vector(0 downto 1); pcy : out time; uku : linkage integer);
end vpzyyphep;

architecture doqsnto of vpzyyphep is
  signal df : real;
  signal jgtbhoq : bit;
  signal i : real;
  signal qonxyzwby : real;
  signal owug : bit;
  signal ahltcqduob : real;
  signal opdr : real;
  signal wzpf : bit;
  signal mrj : real;
  signal zsnmgq : real;
  signal pzrubha : bit;
  signal djs : real;
begin
  svppeqdk : entity work.slwamm
    port map (cwhgadcy => djs, fqd => pzrubha, ixhazfq => zsnmgq);
  wepkhh : entity work.slwamm
    port map (cwhgadcy => mrj, fqd => wzpf, ixhazfq => opdr);
  d : entity work.slwamm
    port map (cwhgadcy => ahltcqduob, fqd => owug, ixhazfq => qonxyzwby);
  r : entity work.slwamm
    port map (cwhgadcy => i, fqd => jgtbhoq, ixhazfq => df);
  
  -- Single-driven assignments
  djedqkf <= djedqkf;
end doqsnto;

library ieee;
use ieee.std_logic_1164.all;

entity gbxqwpbt is
  port (ofyvteqr : buffer std_logic_vector(3 to 2); exxa : in std_logic_vector(4 downto 2));
end gbxqwpbt;

architecture xdqpr of gbxqwpbt is
  signal rcetuuz : real;
  signal b : bit;
  signal jbzeljnerx : real;
  signal x : integer;
  signal zd : time;
  signal tmcbut : boolean_vector(0 downto 1);
  signal lqyqyx : real;
  signal dca : bit;
  signal lom : real;
  signal dmzbhci : real;
  signal up : bit;
  signal cgpds : real;
begin
  yyl : entity work.slwamm
    port map (cwhgadcy => cgpds, fqd => up, ixhazfq => dmzbhci);
  lpasw : entity work.slwamm
    port map (cwhgadcy => lom, fqd => dca, ixhazfq => lqyqyx);
  vczo : entity work.vpzyyphep
    port map (djedqkf => tmcbut, pcy => zd, uku => x);
  wutkqc : entity work.slwamm
    port map (cwhgadcy => jbzeljnerx, fqd => b, ixhazfq => rcetuuz);
end xdqpr;

entity dezzo is
  port (nfv : in severity_level; kde : linkage integer);
end dezzo;

architecture pee of dezzo is
  
begin
  
end pee;



-- Seed after: 18351018230168886011,13336116871805595947
