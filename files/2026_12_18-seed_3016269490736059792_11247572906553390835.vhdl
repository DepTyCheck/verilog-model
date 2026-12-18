-- Seed: 3016269490736059792,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity qu is
  port (yvholxda : inout std_logic; d : inout integer; h : out integer);
end qu;

architecture cccvwvxl of qu is
  
begin
  -- Multi-driven assignments
  yvholxda <= '1';
  yvholxda <= 'H';
  yvholxda <= yvholxda;
end cccvwvxl;

entity jty is
  port (gbvwst : out bit);
end jty;

library ieee;
use ieee.std_logic_1164.all;

architecture vsjocg of jty is
  signal vgnuazi : integer;
  signal ghmgwk : integer;
  signal uguka : integer;
  signal tpeziotk : integer;
  signal livdaoozp : integer;
  signal rv : integer;
  signal otdpcrtfz : integer;
  signal uu : integer;
  signal umf : std_logic;
begin
  cclgvrdo : entity work.qu
    port map (yvholxda => umf, d => uu, h => otdpcrtfz);
  egw : entity work.qu
    port map (yvholxda => umf, d => rv, h => livdaoozp);
  mdbhj : entity work.qu
    port map (yvholxda => umf, d => tpeziotk, h => uguka);
  gzscw : entity work.qu
    port map (yvholxda => umf, d => ghmgwk, h => vgnuazi);
  
  -- Single-driven assignments
  gbvwst <= gbvwst;
  
  -- Multi-driven assignments
  umf <= '0';
  umf <= '1';
  umf <= umf;
  umf <= umf;
end vsjocg;

entity ebqpgyuy is
  port (dutkdmnub : buffer time);
end ebqpgyuy;

architecture bgisgvd of ebqpgyuy is
  
begin
  -- Single-driven assignments
  dutkdmnub <= dutkdmnub;
end bgisgvd;



-- Seed after: 2198253409246452065,11247572906553390835
