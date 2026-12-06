-- Seed: 11496833118711749469,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity xjxtmqqvb is
  port (kjklvmvuz : linkage std_logic; lbbkqjzqn : inout time_vector(4 to 1); bwbwlhj : in integer);
end xjxtmqqvb;

architecture jkfeiirigv of xjxtmqqvb is
  
begin
  
end jkfeiirigv;

library ieee;
use ieee.std_logic_1164.all;

entity jvxam is
  port (kkpwzjz : out std_logic; qxmdd : buffer integer);
end jvxam;

architecture fpoqwibu of jvxam is
  
begin
  -- Single-driven assignments
  qxmdd <= 8#41617#;
  
  -- Multi-driven assignments
  kkpwzjz <= 'L';
  kkpwzjz <= '1';
  kkpwzjz <= '0';
end fpoqwibu;

entity gze is
  port (kfwwgj : buffer integer);
end gze;

library ieee;
use ieee.std_logic_1164.all;

architecture kishsmw of gze is
  signal ur : time_vector(4 to 1);
  signal j : integer;
  signal mqpfrk : time_vector(4 to 1);
  signal hzjvfcc : std_logic;
  signal twyxamplb : integer;
  signal lwmfokc : time_vector(4 to 1);
  signal rx : std_logic;
begin
  ly : entity work.xjxtmqqvb
    port map (kjklvmvuz => rx, lbbkqjzqn => lwmfokc, bwbwlhj => twyxamplb);
  gsvzwqx : entity work.xjxtmqqvb
    port map (kjklvmvuz => hzjvfcc, lbbkqjzqn => mqpfrk, bwbwlhj => j);
  bm : entity work.xjxtmqqvb
    port map (kjklvmvuz => rx, lbbkqjzqn => ur, bwbwlhj => kfwwgj);
  
  -- Single-driven assignments
  j <= 8#7_3_0_3#;
  kfwwgj <= kfwwgj;
  twyxamplb <= 04140;
  
  -- Multi-driven assignments
  hzjvfcc <= 'H';
  rx <= hzjvfcc;
  hzjvfcc <= '1';
end kishsmw;



-- Seed after: 15605156773059828748,15332573895350793837
