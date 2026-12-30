-- Seed: 7603283766714879681,10066901863146277547

entity uak is
  port (ocebpu : in integer; isuop : buffer time);
end uak;

architecture exwts of uak is
  
begin
  -- Single-driven assignments
  isuop <= 16#1# ns;
end exwts;

entity nrn is
  port (xpv : inout boolean_vector(4 downto 4));
end nrn;

architecture h of nrn is
  signal dscoamjzif : time;
  signal dxie : time;
  signal wzxin : integer;
begin
  tjr : entity work.uak
    port map (ocebpu => wzxin, isuop => dxie);
  dyc : entity work.uak
    port map (ocebpu => wzxin, isuop => dscoamjzif);
  
  -- Single-driven assignments
  xpv <= (others => FALSE);
  wzxin <= wzxin;
end h;

entity j is
  port (eu : in bit_vector(0 to 2); wkgqwbjj : linkage integer);
end j;

architecture brnnnd of j is
  signal bydpwxfzi : time;
  signal lgya : integer;
  signal mux : time;
  signal uyqoxjvl : integer;
begin
  czggaws : entity work.uak
    port map (ocebpu => uyqoxjvl, isuop => mux);
  qhltnqrs : entity work.uak
    port map (ocebpu => lgya, isuop => bydpwxfzi);
  
  -- Single-driven assignments
  uyqoxjvl <= uyqoxjvl;
  lgya <= 8#4_5_2_0_5#;
end brnnnd;

entity rk is
  port (uhu : in integer);
end rk;

architecture rmwov of rk is
  signal ullbsi : bit_vector(0 to 2);
  signal a : integer;
  signal c : bit_vector(0 to 2);
  signal kgaphs : integer;
  signal riozfkieem : bit_vector(0 to 2);
  signal l : time;
  signal ppsqpgqb : integer;
begin
  fhonbsqb : entity work.uak
    port map (ocebpu => ppsqpgqb, isuop => l);
  qukmzg : entity work.j
    port map (eu => riozfkieem, wkgqwbjj => kgaphs);
  qndrvtef : entity work.j
    port map (eu => c, wkgqwbjj => a);
  csfkmu : entity work.j
    port map (eu => ullbsi, wkgqwbjj => ppsqpgqb);
  
  -- Single-driven assignments
  riozfkieem <= riozfkieem;
end rmwov;



-- Seed after: 7841972612933097671,10066901863146277547
