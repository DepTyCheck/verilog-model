-- Seed: 8272782427800807295,13336116871805595947

entity la is
  port (zjcn : linkage severity_level; fa : inout boolean_vector(4 downto 3));
end la;

architecture hayum of la is
  
begin
  -- Single-driven assignments
  fa <= (TRUE, FALSE);
end hayum;



-- Seed after: 12710009799973903749,13336116871805595947
