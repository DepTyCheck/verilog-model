-- Seed: 14377280202401168538,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity rwuz is
  port (owuhgbu : buffer std_logic_vector(1 downto 3); kuaqe : linkage integer; xjaerypb : out std_logic);
end rwuz;

architecture jj of rwuz is
  
begin
  -- Multi-driven assignments
  xjaerypb <= 'X';
  xjaerypb <= '1';
end jj;

entity ukj is
  port (v : in time_vector(4 to 2); oxjygdwv : linkage real);
end ukj;

library ieee;
use ieee.std_logic_1164.all;

architecture efwqvl of ukj is
  signal fhmx : std_logic;
  signal stso : integer;
  signal aebuzqugft : std_logic_vector(1 downto 3);
begin
  mmgrarf : entity work.rwuz
    port map (owuhgbu => aebuzqugft, kuaqe => stso, xjaerypb => fhmx);
  
  -- Multi-driven assignments
  aebuzqugft <= aebuzqugft;
end efwqvl;

entity jhblft is
  port (zdp : linkage integer_vector(4 downto 3));
end jhblft;

library ieee;
use ieee.std_logic_1164.all;

architecture x of jhblft is
  signal ydeemb : integer;
  signal s : std_logic_vector(1 downto 3);
  signal xhbml : std_logic;
  signal rxgis : integer;
  signal g : std_logic;
  signal ofxnhpcpa : integer;
  signal suyamsrqh : std_logic_vector(1 downto 3);
  signal gtjxag : real;
  signal keod : time_vector(4 to 2);
begin
  yknrpy : entity work.ukj
    port map (v => keod, oxjygdwv => gtjxag);
  ekqdzw : entity work.rwuz
    port map (owuhgbu => suyamsrqh, kuaqe => ofxnhpcpa, xjaerypb => g);
  wf : entity work.rwuz
    port map (owuhgbu => suyamsrqh, kuaqe => rxgis, xjaerypb => xhbml);
  oq : entity work.rwuz
    port map (owuhgbu => s, kuaqe => ydeemb, xjaerypb => xhbml);
  
  -- Single-driven assignments
  keod <= keod;
  
  -- Multi-driven assignments
  suyamsrqh <= suyamsrqh;
  xhbml <= 'H';
end x;



-- Seed after: 15685799804053103831,4483133019030050441
