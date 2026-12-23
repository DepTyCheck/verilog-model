-- Seed: 18071228563709476909,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity tbdrja is
  port (uicaqocg : in std_logic_vector(3 downto 1); bfvtmedhxa : out std_logic; mffnqg : inout integer);
end tbdrja;

architecture wui of tbdrja is
  
begin
  -- Multi-driven assignments
  bfvtmedhxa <= 'L';
  bfvtmedhxa <= 'X';
end wui;

entity apxkqpsvon is
  port (rswnagvv : out time_vector(4 to 3); bcyxqy : inout time_vector(2 to 4));
end apxkqpsvon;

library ieee;
use ieee.std_logic_1164.all;

architecture xlrenhpqa of apxkqpsvon is
  signal ylud : integer;
  signal mca : std_logic;
  signal ps : integer;
  signal dgrkudn : std_logic;
  signal st : std_logic_vector(3 downto 1);
  signal tftww : integer;
  signal rkbmtqxpgy : std_logic;
  signal suqbwn : std_logic_vector(3 downto 1);
begin
  jp : entity work.tbdrja
    port map (uicaqocg => suqbwn, bfvtmedhxa => rkbmtqxpgy, mffnqg => tftww);
  oj : entity work.tbdrja
    port map (uicaqocg => st, bfvtmedhxa => dgrkudn, mffnqg => ps);
  uoowt : entity work.tbdrja
    port map (uicaqocg => st, bfvtmedhxa => mca, mffnqg => ylud);
  
  -- Single-driven assignments
  bcyxqy <= bcyxqy;
  rswnagvv <= rswnagvv;
end xlrenhpqa;



-- Seed after: 12294666524076517635,4264563900916752515
