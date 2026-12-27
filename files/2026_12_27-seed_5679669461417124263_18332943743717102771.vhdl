-- Seed: 5679669461417124263,18332943743717102771

entity eql is
  port (brgorhutdd : in string(5 to 1); tjfa : out real; yrazmue : buffer boolean);
end eql;

architecture b of eql is
  
begin
  -- Single-driven assignments
  tjfa <= 2#1_0.1_1_1_1_0#;
  yrazmue <= yrazmue;
end b;

entity fxrcczwk is
  port (wdbijdcn : buffer integer_vector(1 downto 4); rnsezmqzxo : in time);
end fxrcczwk;

architecture zi of fxrcczwk is
  signal kr : boolean;
  signal hxacgbhuak : real;
  signal kmnid : boolean;
  signal i : real;
  signal ahysqigclm : string(5 to 1);
  signal vcquszrqid : boolean;
  signal jstatuieax : real;
  signal zhhvvevubt : string(5 to 1);
begin
  fniiqm : entity work.eql
    port map (brgorhutdd => zhhvvevubt, tjfa => jstatuieax, yrazmue => vcquszrqid);
  jrlpcjqgnk : entity work.eql
    port map (brgorhutdd => ahysqigclm, tjfa => i, yrazmue => kmnid);
  rinhvft : entity work.eql
    port map (brgorhutdd => ahysqigclm, tjfa => hxacgbhuak, yrazmue => kr);
  
  -- Single-driven assignments
  ahysqigclm <= zhhvvevubt;
end zi;

entity j is
  port (f : inout boolean);
end j;

architecture osdod of j is
  signal dmmk : real;
  signal mdoepk : boolean;
  signal ascubuooxa : real;
  signal ov : string(5 to 1);
  signal lwlvgfk : time;
  signal qeyh : integer_vector(1 downto 4);
begin
  qsn : entity work.fxrcczwk
    port map (wdbijdcn => qeyh, rnsezmqzxo => lwlvgfk);
  uqzqk : entity work.eql
    port map (brgorhutdd => ov, tjfa => ascubuooxa, yrazmue => mdoepk);
  jhdemfyiu : entity work.eql
    port map (brgorhutdd => ov, tjfa => dmmk, yrazmue => f);
  
  -- Single-driven assignments
  ov <= (others => ' ');
end osdod;



-- Seed after: 2001406768472775846,18332943743717102771
