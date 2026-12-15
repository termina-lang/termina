-- | The calls to SysFile through system_entry: size, read_bytes and status are
-- outputs that the call assigns whole, and data in read_file is filled in part.
module Pipeline.Positive.SysFileSpec (spec) where

import Pipeline.Common (compileErrorCode)

import Data.Text (pack)
import Test.Hspec

-- | A periodic task with an access port to system_entry whose action has the
-- given body.
program :: String -> String
program body =
    "task class UserTask {\n" ++
    "    timer_port : sink TimeVal triggers tick;\n" ++
    "    sys : access SystemAPI;\n" ++
    "    action tick(&priv self, _t : TimeVal) {\n" ++
    "        let path : [char; 256] = \"data.bin\";\n" ++
    body ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "emitter timer : PeriodicTimer = { period = {tv_sec = 1, tv_usec = 0} };\n" ++
    "#[priority(10)]\n" ++
    "task t : UserTask = { timer_port <- timer, sys <-> system_entry };\n"

-- | Prints the size given when the status is a success.
printOnSuccess :: String -> String
printOnSuccess size =
    "        match status {\n" ++
    "            case Success => { self->sys.println_usize(" ++ size ++ ", SysPrintBase::Decimal); }\n" ++
    "            case Failure(_e) => { }\n" ++
    "        }\n"

spec :: Spec
spec = describe "Pipeline: SysFile" $ do

  it "accepts file_size with size and status by &out" $
    compileErrorCode (program $
      "        var size : usize;\n" ++
      "        var status : Status<SysFileError>;\n" ++
      "        self->sys.file_size(&path, &out size, &out status);\n" ++
      printOnSuccess "size")
      `shouldBe` Nothing

  it "accepts read_file with data by &mut and read_bytes and status by &out" $
    compileErrorCode (program $
      "        var data : [u8; 4096] = [0 : u8; 4096];\n" ++
      "        var read_bytes : usize;\n" ++
      "        var status : Status<SysFileError>;\n" ++
      "        self->sys.read_file(&path, 0 : usize, &mut data, 16 : usize, &out read_bytes, &out status);\n" ++
      "        self->sys.println_u8(data[0], SysPrintBase::Decimal);\n" ++
      printOnSuccess "read_bytes")
      `shouldBe` Nothing

  it "rejects the status of create_file by &mut (SE-011)" $
    compileErrorCode (program $
      "        var status : Status<SysFileError> = Success;\n" ++
      "        self->sys.create_file(&path, &mut status);\n" ++
      printOnSuccess "0 : usize")
      `shouldBe` Just (pack "SE-011")

  it "rejects the size of file_size by &mut (SE-011)" $
    compileErrorCode (program $
      "        var size : usize = 0 : usize;\n" ++
      "        var status : Status<SysFileError>;\n" ++
      "        self->sys.file_size(&path, &mut size, &out status);\n" ++
      printOnSuccess "size")
      `shouldBe` Just (pack "SE-011")
