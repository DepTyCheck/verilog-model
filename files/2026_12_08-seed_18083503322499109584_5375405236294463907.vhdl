-- Seed: 18083503322499109584,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity gbytod is
  port (pzvgjin : inout std_logic);
end gbytod;

architecture eekntwty of gbytod is
  
begin
  -- Multi-driven assignments
  pzvgjin <= 'Z';
end eekntwty;

entity twvkx is
  port (uutdvnazby : buffer bit);
end twvkx;

library ieee;
use ieee.std_logic_1164.all;

architecture qqrw of twvkx is
  signal csui : std_logic;
  signal wtdwznbt : std_logic;
begin
  ujixb : entity work.gbytod
    port map (pzvgjin => wtdwznbt);
  wumgkq : entity work.gbytod
    port map (pzvgjin => csui);
  cwukiuz : entity work.gbytod
    port map (pzvgjin => csui);
  
  -- Single-driven assignments
  uutdvnazby <= '0';
end qqrw;

library ieee;
use ieee.std_logic_1164.all;

entity vucz is
  port (ehhqzofpa : buffer std_logic; ilh : out integer; uoafvwevw : out time);
end vucz;

architecture lyvd of vucz is
  
begin
  utbzvatnia : entity work.gbytod
    port map (pzvgjin => ehhqzofpa);
  
  -- Single-driven assignments
  uoafvwevw <= 8#063# ps;
  ilh <= 2#001#;
  
  -- Multi-driven assignments
  ehhqzofpa <= ehhqzofpa;
  ehhqzofpa <= 'L';
  ehhqzofpa <= ehhqzofpa;
  ehhqzofpa <= ehhqzofpa;
end lyvd;



-- Seed after: 5601516134034986803,5375405236294463907
