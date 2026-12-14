-- Seed: 2862749644071513543,6550258720498920545

entity agfjo is
  port (dheowbl : out character; vzqf : in character; zibrws : buffer time);
end agfjo;

architecture qonjvfv of agfjo is
  
begin
  -- Single-driven assignments
  zibrws <= 2#10# ms;
  dheowbl <= vzqf;
end qonjvfv;

entity qh is
  port (dqolz : out integer; tusox : buffer integer; qkftmhcdyl : linkage real);
end qh;

architecture hzx of qh is
  signal pmemtfydfr : time;
  signal wjlhxwv : time;
  signal blkzb : character;
  signal kevndgzk : character;
begin
  yuenxehl : entity work.agfjo
    port map (dheowbl => kevndgzk, vzqf => blkzb, zibrws => wjlhxwv);
  ymgudhjqe : entity work.agfjo
    port map (dheowbl => blkzb, vzqf => kevndgzk, zibrws => pmemtfydfr);
  
  -- Single-driven assignments
  tusox <= dqolz;
end hzx;

library ieee;
use ieee.std_logic_1164.all;

entity wv is
  port ( ifabmnjhan : linkage std_logic_vector(3 to 2)
  ; m : inout bit_vector(3 downto 3)
  ; pcofhuebq : out boolean_vector(2 to 2)
  ; g : buffer severity_level
  );
end wv;

architecture kw of wv is
  signal f : time;
  signal rojkjbd : character;
  signal yic : time;
  signal wx : character;
  signal bjhivv : time;
  signal ywg : character;
  signal von : time;
  signal n : character;
  signal yrq : character;
begin
  lon : entity work.agfjo
    port map (dheowbl => yrq, vzqf => n, zibrws => von);
  wyjpboe : entity work.agfjo
    port map (dheowbl => ywg, vzqf => yrq, zibrws => bjhivv);
  icvrdzqeo : entity work.agfjo
    port map (dheowbl => wx, vzqf => ywg, zibrws => yic);
  dfd : entity work.agfjo
    port map (dheowbl => rojkjbd, vzqf => yrq, zibrws => f);
  
  -- Single-driven assignments
  m <= (others => '1');
  g <= FAILURE;
  pcofhuebq <= (others => FALSE);
  n <= 'l';
end kw;



-- Seed after: 2511588834078017578,6550258720498920545
